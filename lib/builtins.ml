open! Core
open! Ox
open! Import

let print_traces = Dynamic.make true

let mk1 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make1 name impl)
;;

let mk2 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make2 name impl)
;;

let mk3 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make3 name impl)
;;

(* The origin of [builtins.listToAttrs list], whose elements, which have been forced, have
   [names]. Each attribute is defined where its element's [value] is. That's worked out
   immediately, since the elements would otherwise be retained. *)
let list_to_attrs_origin par ~loc list ~names : Origin.t =
  let location i =
    Value.Attrs.location
      (Value.to_attrs_exn par ~loc (Iarray.get list i))
      Ident.Predef.value
  in
  if Iarray.is_empty list
  then Unknown
  else (
    (* The elements are usually all made by the same expression, so have the same location *)
    let first = location 0 in
    let mutable same = true in
    for i = 1 to Iarray.length list - 1 do
      if same && not (phys_equal (location i) first) then same <- false
    done;
    match first with
    | Null when same -> Unknown
    | This loc when same -> Same loc
    | _ ->
      let mutable locations = Map.empty (module Ident) in
      (* The first element with a name is used, so it's set last *)
      for i = Iarray.length list - 1 downto 0 do
        let key = Iarray.get names i in
        locations
        <- (match location i with
            | This data -> Map.set locations ~key ~data
            | Null -> Map.remove locations key)
      done;
      Located { locations; rest = Unknown })
;;

(* Wrap the implementation of a builtin which is strict in all of its arguments, to force
   them in parallel. If more than one argument raises, the exception from the first one is
   raised. *)
let strict2 impl par ~(env : Env.t) ~(loc : Location.t) #((a : Value.t), (b : Value.t)) =
  let #(a, b) =
    Parallel.fork_join2
      par
      (fun par -> Value.recursive_force par a)
      (fun par -> Value.recursive_force par b)
  in
  impl par ~env ~loc #(a, b)
;;

let strict3
  impl
  par
  ~env
  ~(loc : Location.t)
  #((a : Value.t), (b : Value.t), (c : Value.t))
  =
  let #(a, b, c) =
    Parallel.fork_join3
      par
      (fun par -> Value.recursive_force par a)
      (fun par -> Value.recursive_force par b)
      (fun par -> Value.recursive_force par c)
  in
  impl par ~env ~loc #(a, b, c)
;;

(* A port of [baseNameOf] from nix's libutil/file-system.cc. Only one trailing slash is
   removed, so ["a//"] has an empty base name. *)
let base_name_of s =
  let len = String.length s in
  if len = 0
  then ""
  else (
    let last = if len > 1 && Char.equal s.[len - 1] '/' then len - 2 else len - 1 in
    let rec start i = if i < 0 || Char.equal s.[i] '/' then i + 1 else start (i - 1) in
    let start = start last in
    String.sub s ~pos:start ~len:(last - start + 1))
;;

(* Everything before the last [/], which is [/] if that's the first character, and [.] if
   there isn't one. A trailing [/] counts, so ["a/b/"] gives ["a/b"]. *)
let dir_of s =
  let rec last_slash i =
    if i < 0 || Char.equal s.[i] '/' then i else last_slash (i - 1)
  in
  match last_slash (String.length s - 1) with
  | -1 -> "."
  | 0 -> "/"
  | i -> String.prefix s i
;;

(* [replaceStrings]'s loop, as top-level functions so that it doesn't allocate closures *)
module Replace_strings = struct
  (* The index of the first string in [from] at [pos] in [s] *)
  let rec find_from s ~from ~pos i : int or_null =
    if i = Iarray.length from
    then Null
    else if String.is_substring_at s ~pos ~substring:(Iarray.get from i)
    then This i
    else find_from s ~from ~pos (i + 1)
  ;;

  (* Copies the character of [s] at [pos] to [buf], if there is one, and returns the next
     position *)
  let copy_char s buf pos =
    if pos < String.length s then Buffer.add_char buf (String.unsafe_get s pos);
    pos + 1
  ;;

  (* Replaces from [pos] in [s] into [buf], and returns [context] with the contexts of the
     replacements used. An empty string in [from] matches at every position, including the
     end. *)
  let rec loop (par : Parallel.t @ local) ~loc s ~from ~to_ buf pos context =
    if pos <= String.length s
    then (
      let #(next, context) =
        match find_from s ~from ~pos 0 with
        | Null -> #(copy_char s buf pos, context)
        | This i ->
          (* Replacements are only forced if they're used *)
          let replacement = Value.recursive_force par (Iarray.get to_ i) in
          Buffer.add_string buf (Value.string_exn par ~loc replacement);
          let context =
            String_context.union_or_null context (Value.context replacement)
          in
          let from_i = Iarray.get from i in
          #( (if String.is_empty from_i
              then copy_char s buf pos
              else pos + String.length from_i)
           , context )
      in
      loop par ~loc s ~from ~to_ buf next context)
    else context
  ;;
end

(* A port of [compareVersions] from nix's libstore/names.cc. Components are compared in
   place, as spans of the version strings, so comparing doesn't allocate. *)
module Version = struct
  let is_sep c = Char.equal c '.' || Char.equal c '-'
  let is_other c = not (Char.is_digit c || is_sep c)

  let rec skip_while s pos ~f =
    if pos < String.length s && f (String.unsafe_get s pos)
    then skip_while s (pos + 1) ~f
    else pos
  ;;

  (* The start and stop of the next component of [s] from [pos]. Components are separated
     by [.] and [-], and also split between digits and non-digits. *)
  let next_component s pos =
    let start = skip_while s pos ~f:is_sep in
    let stop =
      if start >= String.length s
      then start
      else if Char.is_digit (String.unsafe_get s start)
      then skip_while s start ~f:Char.is_digit
      else skip_while s start ~f:is_other
    in
    #(start, stop)
  ;;

  (* Nix parses numeric components as a C++ [int], so ones which don't fit are compared as
     strings *)
  let max_number = Int32.(to_int_exn max_value)

  let rec parse_number s ~pos ~stop n : int or_null =
    if pos = stop
    then This n
    else (
      let n = (n * 10) + Char.get_digit_exn (String.unsafe_get s pos) in
      if n > max_number then Null else parse_number s ~pos:(pos + 1) ~stop n)
  ;;

  (* A component is all digits or has none *)
  let to_number s ~start ~stop =
    if start = stop || not (Char.is_digit (String.unsafe_get s start))
    then Null
    else parse_number s ~pos:start ~stop 0
  ;;

  let is_pre s ~start ~stop =
    stop - start = 3 && String.is_substring_at s ~pos:start ~substring:"pre"
  ;;

  (* Whether the span of [s1] is less than the span of [s2], bytewise *)
  let rec span_less s1 ~pos1 ~stop1 s2 ~pos2 ~stop2 =
    if pos2 = stop2
    then false
    else if pos1 = stop1
    then true
    else (
      let c1 = String.unsafe_get s1 pos1 in
      let c2 = String.unsafe_get s2 pos2 in
      if Char.equal c1 c2
      then span_less s1 ~pos1:(pos1 + 1) ~stop1 s2 ~pos2:(pos2 + 1) ~stop2
      else Char.( < ) c1 c2)
  ;;

  let component_less s1 ~start1 ~stop1 s2 ~start2 ~stop2 =
    let pre1 = is_pre s1 ~start:start1 ~stop:stop1 in
    let pre2 = is_pre s2 ~start:start2 ~stop:stop2 in
    match
      to_number s1 ~start:start1 ~stop:stop1, to_number s2 ~start:start2 ~stop:stop2
    with
    | This n1, This n2 -> n1 < n2
    | _, This _ when start1 = stop1 -> true
    | _ when pre1 && not pre2 -> true
    | _ when pre2 -> false
    (* Assume that [2.3a] < [2.3.1] *)
    | _, This _ -> true
    | This _, _ -> false
    | Null, Null -> span_less s1 ~pos1:start1 ~stop1 s2 ~pos2:start2 ~stop2
  ;;

  let compare v1 v2 =
    let rec loop p1 p2 =
      if p1 >= String.length v1 && p2 >= String.length v2
      then 0
      else (
        let #(start1, stop1) = next_component v1 p1 in
        let #(start2, stop2) = next_component v2 p2 in
        if component_less v1 ~start1 ~stop1 v2 ~start2 ~stop2
        then -1
        else if component_less
                  v2
                  ~start1:start2
                  ~stop1:stop2
                  v1
                  ~start2:start1
                  ~stop2:stop1
        then 1
        else loop stop1 stop2)
    in
    loop 0 0
  ;;
end

let import = ref { portable = (fun _ ~store:_ _ -> assert false) }

module Private = struct
  let set_import f = import := { portable = f }
end

(* SAFETY: This ref is not changed after toplevel initialization *)
let import par ~store path = !(Obj.magic_uncontended import).portable par ~store path

(* Nix's [addPath], for [builtins.path] and [builtins.filterSource]: add [path] to the
   store, and return its store path as a string that refers to it. [filter] is a function
   that's called with each path under [path], as a string, and what kind of file it is. *)
let add_path par ~env ~loc ~name ~method_ ~(filter : Value.t or_null) ~hash path =
  (* Named after the path before its symlinks are resolved *)
  let name =
    match name with
    | This name -> name
    | Null ->
      (match File_path.Absolute.basename path with
       | Some part -> File_path.Part.to_string part
       | None -> "")
  in
  let path = Filesystem.resolve_symlinks ~loc path in
  let filter =
    match filter with
    | Null -> Null
    | This filter ->
      This
        (fun #(path, kind) ->
          Eval.apply
            par
            ~env
            ~loc
            filter
            (stack_
              [: { global = String path }
               ; { global = String (Filesystem.Entry_kind.to_string kind) }
              :])
          |> Value.to_bool_exn par ~loc)
  in
  let store_path =
    Store.add_path_with (Env.store env) ~loc ~name ~method_ ~filter ~hash path
  in
  Value.create_string_with_context
    (Store_path.to_string store_path)
    (String_context.of_list [ Opaque { path = store_path } ])
;;

(* A builtin like [isList], which says whether its argument has a particular type *)
let type_check name (has_type : Value.t -> bool) =
  mk1 name
  @@ fun par ~env:_ ~loc:_ v -> Value.of_bool (has_type (Value.recursive_force par v))
;;

let toplevel_builtins =
  [ (mk1 "baseNameOf"
     @@ fun par ~env ~loc v ->
     let #(s, context) =
       Eval.coerce_to_string_with_context
         par
         ~env
         ~loc
         ~kind:Value.Coercion_kind.without_importing_paths
         v
     in
     Value.create_string_with_context (base_name_of s) context)
  ; (mk1 "dirOf"
     @@ fun par ~env ~loc v ->
     match Value.recursive_force par v with
     | Path path -> Path (File_path.Absolute.dirname_defaulting_to_root path)
     | v ->
       let #(s, context) =
         Eval.coerce_to_string_with_context
           par
           ~env
           ~loc
           ~kind:Value.Coercion_kind.without_importing_paths
           v
       in
       Value.create_string_with_context (dir_of s) context)
  ; (mk1 "abort"
     @@ fun par ~env ~loc msg ->
     let msg =
       msg
       |> Value.recursive_force par
       |> Eval.coerce_to_string
            par
            ~env
            ~loc
            ~kind:{ strong = false; import_paths = false }
     in
     (* The message can be several lines, so it goes in a note *)
     Diagnostic.raise
       ~loc
       ~notes:[ msg ]
       "evaluation aborted with the following error message")
  ; (mk1 "throw"
     @@ fun par ~env ~loc msg ->
     let msg =
       msg
       |> Value.recursive_force par
       |> Eval.coerce_to_string
            par
            ~env
            ~loc
            ~kind:{ strong = false; import_paths = false }
     in
     (* The message can be several lines, so it goes in a note *)
     Diagnostic.raise
       ~catchable:true
       ~loc
       ~notes:[ msg ]
       "an error was thrown with the following message")
  ; (mk1 "toString"
     @@ fun par ~env ~loc v ->
     let #(s, context) =
       Eval.coerce_to_string_with_context
         par
         ~env
         ~loc
         ~kind:Value.Coercion_kind.for_to_string
         v
     in
     Value.create_string_with_context s context)
  ; Ident.of_string "true", Value.True
  ; Ident.of_string "false", False
  ; Ident.of_string "null", Null
  ; (mk1 "import"
     @@ fun par ~env ~loc arg ->
     (* TODO: Realise path *)
     let path = Eval.coerce_to_path par ~env ~loc arg in
     match import par ~store:(Env.store env) path with
     | value -> value
     (* TODO: Other errors from reading the file, such as [Unix_error]s, aren't located
        here, and are reported without a location *)
     | exception Sys_error message ->
       let path = File_path.Absolute.to_string path in
       let reason =
         String.chop_prefix message ~prefix:(path ^ ": ") |> Option.value ~default:message
       in
       Diagnostic.raise ~loc [%string "cannot import %{Diagnostic.quote path}: %{reason}"]
    )
  ; type_check "isNull" (function
      | Null -> true
      | _ -> false)
  ; (mk2 "map"
     @@ strict2
     @@ fun par ~env ~loc #(f, l) ->
     (* One context for all of the elements, as in [genList] *)
     let ctx = env, loc, f in
     l
     |> Value.to_list_exn par ~loc
     |> Iarray.map ~f:(fun elt ->
       Value.thunk (fun par ->
         let env, loc, f = ctx in
         Eval.apply1 par ~env ~loc f elt))
     |> Value.List)
  ; (mk2 "removeAttrs"
     @@ fun par ~env ~loc #(set, list) ->
     let #(attrs, list) =
       Parallel.fork_join2
         par
         (fun par -> Value.force_attrs_exn par ~loc set)
         (fun par ->
           Value.to_list_exn par ~loc list
           |> Parallel.Arrays.Iarray.of_iarray
           |> Parallel.Arrays.Iarray.map par ~f:(fun par v ->
             Ident.of_string (Value.string_without_context_exn par ~loc v))
           |> Parallel.Arrays.Iarray.to_iarray)
     in
     let #{ Value.Attrs.attrs; origin } = Value.to_attrs_exn par ~loc attrs in
     Attrs
       #{ attrs = Iarray.fold list ~init:attrs ~f:(fun set attr -> Map.remove set attr)
        ; origin
        })
  ; mk1 "derivation" Derivation_builtins.derivation
  ; mk1 "derivationStrict" Derivation_builtins.derivation_strict
  ; (mk1 "placeholder"
     @@ fun par ~env:_ ~loc output ->
     (* A string that the builder replaces with the path of [output] *)
     let output = Value.string_without_context_exn par ~loc output in
     Value.String
       ("/"
        ^ Nix_hash.to_string
            (Nix_hash.digest_string Sha256 ("nix-output:" ^ output))
            Nix32))
  ; (mk1 "fetchTarball"
     @@ fun par ~env ~loc args ->
     let string v = Value.string_without_context_exn par ~loc v in
     let #(url, sha256, name) =
       match Value.recursive_force par args with
       | Attrs #{ attrs; origin = _ } ->
         Map.iter_keys attrs ~f:(fun key ->
           match Ident.name key with
           | "url" | "sha256" | "name" -> ()
           | name ->
             Diagnostic.raise
               ~loc
               [%string "unsupported argument '%{name}' to 'fetchTarball'"]);
         let find name =
           match Map.find_or_null attrs (Ident.of_string name) with
           | This v -> This (string v)
           | Null -> Null
         in
         let url =
           match find "url" with
           | This url -> url
           | Null -> Diagnostic.raise ~loc "'url' argument required"
         in
         #(url, find "sha256", find "name")
       | url -> #(string url, Null, Null)
     in
     let url =
       match String.chop_prefix url ~prefix:"channel:" with
       | Some channel -> [%string "https://channels.nixos.org/%{channel}/nixexprs.tar.xz"]
       | None -> url
     in
     let name =
       match name with
       | Null -> "source"
       | This "" -> String.rsplit2 url ~on:'/' |> Option.value_map ~f:snd ~default:url
       | This name -> name
     in
     let hash =
       match sha256 with
       | Null -> Null
       (* An empty hash is one that isn't known yet, and fetching says what it is *)
       | This "" -> This (Nix_hash.zero Sha256)
       | This sha256 -> This (Nix_hash.parse_exn ~loc sha256 ~algorithm:(This Sha256))
     in
     let path =
       Store.fetch_tarball
         par
         (Env.store env)
         ~loc
         ~name
         ~url
         ~hash:
           (match hash with
            | Null -> Null
            | This hash -> This ([%globalize: Nix_hash.t] hash))
     in
     Value.create_string_with_context
       (Store_path.to_string path)
       (String_context.of_list [ Opaque { path } ]))
  ; (mk1 "fetchTree"
     @@ fun par ~env ~loc input ->
     (* TODO: Actually fetch trees. Until then, we use [narHash] to compute the store path *)
     let attrs =
       match Value.recursive_force par input with
       | Attrs #{ attrs; origin = _ } -> attrs
       | _ ->
         Diagnostic.raise
           ~loc
           "'fetchTree' with a URL is not supported; pass a set with a 'narHash'"
     in
     let #(type_, attrs) =
       Parallel.fork_join2
         par
         (fun par ->
           match Map.find_or_null attrs Ident.Predef.type_ with
           | This type_ -> Value.string_without_context_exn par ~loc type_
           | Null ->
             Diagnostic.raise ~loc "argument 'type' is missing in call to 'fetchTree'")
         (fun par ->
           (* Every attribute is forced, and has to be a string, a Boolean or an integer *)
           Parallel.Map.map par attrs ~f:(fun par ~key ~data ->
             let name = Ident.name key in
             match Value.recursive_force par data with
             | (String _ | String_with_context _ | Path _ | True | False) as v -> v
             | Integer i as v ->
               if I64.O.(i < #0L)
               then
                 Diagnostic.raise
                   ~loc
                   [%string
                     "negative value given for 'fetchTree' argument '%{name}': \
                      %{I64.to_string i}"];
               v
             | v when String.equal name "publicKeys" -> v
             | v ->
               Diagnostic.raise
                 ~loc
                 ~notes:[ Value.describe_for_note v ]
                 [%string
                   "argument '%{name}' to 'fetchTree' is %{Value.type_name v} while a \
                    string, Boolean or integer is expected"])
           [@nontail])
     in
     if Map.mem attrs Ident.Predef.name
     then Diagnostic.raise ~loc "argument 'name' isn’t supported in call to 'fetchTree'";
     let find_attr name = Map.find_or_null attrs name in
     let string_attr par name =
       match find_attr name with
       | This ((String _ | String_with_context _ | Path _) as v) ->
         This
           (Eval.coerce_to_string
              par
              ~env
              ~loc
              ~kind:Value.Coercion_kind.without_importing_paths
              v)
       | This v ->
         (match (Value.type_error ~loc ~expected:"a string" v : Nothing.t) with
          | _ -> .)
       | Null -> Null
     in
     let integer_attr name =
       match find_attr name with
       | This (Integer _ as v) -> This v
       | This v ->
         (match (Value.type_error ~loc ~expected:"an integer" v : Nothing.t) with
          | _ -> .)
       | Null -> Null
     in
     let nar_hash =
       match string_attr par Ident.Predef.nar_hash with
       | This nar_hash ->
         Nix_hash.parse_exn ~loc nar_hash ~algorithm:Null |> [%globalize: Nix_hash.t]
       | Null ->
         Diagnostic.raise
           ~loc
           "'fetchTree' without a 'narHash' is not supported, since nox doesn't fetch \
            trees yet"
     in
     let path = Store.tree_path (Env.store env) ~loc ~nar_hash in
     let mutable result =
       Ident.Map.of_alist_exn
         [ ( Ident.Predef.out_path
           , Value.create_string_with_context
               (Store_path.to_string path)
               (String_context.of_list [ Opaque { path } ]) )
         ; Ident.Predef.nar_hash, Value.String (Nix_hash.to_string nar_hash Sri)
         ]
     in
     if [%equal: string] type_ "git"
     then (
       let submodules =
         match find_attr Ident.Predef.submodules with
         | This v -> Value.to_bool_exn par ~loc v |> Value.of_bool
         | Null -> False
       in
       result <- Map.add_exn result ~key:Ident.Predef.submodules ~data:submodules);
     (match string_attr par Ident.Predef.rev with
      | Null -> ()
      | This rev ->
        result <- Map.add_exn result ~key:Ident.Predef.rev ~data:(String rev);
        result
        <- Map.add_exn
             result
             ~key:Ident.Predef.short_rev
             ~data:(String (String.prefix rev 7)));
     (match integer_attr Ident.Predef.rev_count with
      | Null -> ()
      | This count -> result <- Map.add_exn result ~key:Ident.Predef.rev_count ~data:count);
     (match
        #( string_attr par Ident.Predef.dirty_rev
         , string_attr par Ident.Predef.dirty_short_rev )
      with
      | #(This rev, This short_rev) ->
        result <- Map.add_exn result ~key:Ident.Predef.dirty_rev ~data:(String rev);
        result
        <- Map.add_exn result ~key:Ident.Predef.dirty_short_rev ~data:(String short_rev)
      | _ -> ());
     (match integer_attr Ident.Predef.last_modified with
      | Null -> ()
      | This time ->
        let tm = Core_unix.gmtime (Float.of_int (Value.to_int_exn par ~loc time)) in
        let date =
          sprintf
            "%04d%02d%02d%02d%02d%02d"
            (tm.tm_year + 1900)
            (tm.tm_mon + 1)
            tm.tm_mday
            tm.tm_hour
            tm.tm_min
            tm.tm_sec
        in
        result <- Map.add_exn result ~key:Ident.Predef.last_modified ~data:time;
        result
        <- Map.add_exn result ~key:Ident.Predef.last_modified_date ~data:(String date));
     Value.Attrs #{ origin = Unknown; attrs = result })
  ; (mk1 "fromTOML"
     @@ fun par ~env:_ ~loc arg ->
     From_toml.from_toml par ~loc (Value.string_without_context_exn par ~loc arg))
  ]
;;

let builtins =
  [ (mk2 "add" @@ strict2 @@ fun par ~env:_ ~loc #(a, b) -> Value.add par ~loc a b)
  ; (mk2 "addErrorContext"
     @@ fun par ~env ~loc #(message, v) ->
     (* Only forcing [v] is in the context, and the message is only evaluated if that
        raises *)
     match Value.recursive_force par v with
     | v -> v
     | exception Diagnostic.Error diagnostic ->
       let message =
         try
           Eval.coerce_to_string
             par
             ~env
             ~loc
             ~kind:Value.Coercion_kind.without_importing_paths
             message
         with
         | Diagnostic.Error diagnostic ->
           Diagnostic.raise_with_note
             diagnostic
             "while evaluating the error message passed to builtins.addErrorContext"
       in
       Diagnostic.raise_with_note diagnostic message)
  ; (mk2 "all"
     @@ fun par ~env ~loc #(pred, list) ->
     Value.check_function_exn par ~loc pred;
     (* TODO: The elements could be checked in parallel, taking the first [false] or error
        in list order, so that the result is the same. But elements after the first
        [false] can loop forever, or force a thunk that's already being forced, and
        evaluation would wait for them. Speculating like this needs cancellation in
        [Parallel]. *)
     Value.of_bool
       (Iarray.for_all (Value.to_list_exn par ~loc list) ~f:(fun elt ->
          Eval.apply1 par ~env ~loc pred elt |> Value.to_bool_exn par ~loc)))
  ; (mk2 "any"
     @@ fun par ~env ~loc #(pred, list) ->
     Value.check_function_exn par ~loc pred;
     (* TODO: Parallelism, as for [all] *)
     Value.of_bool
       (Iarray.exists (Value.to_list_exn par ~loc list) ~f:(fun elt ->
          Eval.apply1 par ~env ~loc pred elt |> Value.to_bool_exn par ~loc)))
  ; (mk2 "appendContext"
     @@ fun par ~env:_ ~loc #(s, contexts) ->
     let s = Value.recursive_force par s in
     let string = Value.string_exn par ~loc s in
     let #{ Value.Attrs.attrs = contexts; origin = _ } =
       Value.to_attrs_exn par ~loc contexts
     in
     (* The elements for each key. Keys are in order, and are usually canonical store
        paths, so the paths are usually in order already. *)
     let parse_key key =
       match Store_path.parse key with
       | This path -> path
       | Null ->
         Diagnostic.raise
           ~loc
           [%string "context key %{Diagnostic.quote key} is not a store path"]
     in
     match Map.min_elt contexts with
     | None -> Value.create_string_with_context string (Value.context s)
     | Some (first, _) ->
       (* Filled with a path that's replaced *)
       let paths =
         Array.create
           ~len:(Map.length contexts)
           { String_context.By_path.path = parse_key (Ident.name first)
           ; opaque = false
           ; drv_deep = false
           ; outputs = [::]
           }
       in
       let (_ : int) =
         Map.fold contexts ~init:0 ~f:(fun ~key ~data:info i ->
           let key = Ident.name key in
           let path = parse_key key in
           let not_a_derivation what =
             Diagnostic.raise
               ~loc
               [%string
                 "tried to add %{what} context of %{key}, which is not a derivation, to \
                  a string"]
           in
           let #{ Value.Attrs.attrs = info; origin = _ } =
             Value.to_attrs_exn par ~loc info
           in
           let opaque =
             match Map.find_or_null info Ident.Predef.path with
             | This v -> Value.to_bool_exn par ~loc v
             | Null -> false
           in
           let drv_deep =
             match Map.find_or_null info Ident.Predef.all_outputs with
             | This v when Value.to_bool_exn par ~loc v ->
               if not (Store_path.is_derivation path) then not_a_derivation "all-outputs";
               true
             | _ -> false
           in
           let outputs =
             match Map.find_or_null info Ident.Predef.outputs with
             | This v ->
               let outputs = Value.to_list_exn par ~loc v in
               if (not (Iarray.is_empty outputs)) && not (Store_path.is_derivation path)
               then not_a_derivation "derivation output";
               Iarray.map outputs ~f:(Value.string_without_context_exn par ~loc)
             | Null -> [::]
           in
           Array.unsafe_set paths i { path; opaque; drv_deep; outputs };
           i + 1)
       in
       Value.create_string_with_context
         string
         (String_context.union_or_null
            (Value.context s)
            (String_context.of_by_path
               (Iarray.unsafe_of_array__promise_no_mutation paths))))
  ; (mk1 "attrNames"
     @@ fun par ~env:_ ~loc attrs ->
     let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc attrs in
     Map.keys attrs
     |> Iarray.of_list_map ~f:(fun name -> Value.String (Ident.name name))
     |> Value.List)
  ; (mk1 "attrValues"
     @@ fun par ~env:_ ~loc attrs ->
     let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc attrs in
     Value.List (Iarray.of_list (Map.data attrs)))
  ; (mk1 "concatLists"
     @@ fun par ~env:_ ~loc lists ->
     lists
     |> Value.to_list_exn par ~loc
     |> Parallel.Sequence.of_iarray
     |> Parallel.Sequence.concat_map ~f:(fun par elt ->
       Parallel.Sequence.globalize
         (elt |> Value.to_list_exn par ~loc |> Parallel.Sequence.of_iarray) [@nontail])
     |> Parallel.Sequence.to_iarray par
     |> Value.List)
  ; (mk2 "catAttrs"
     @@ strict2
     @@ fun par ~env:_ ~loc #(name, list) ->
     let name = Ident.of_string (Value.string_without_context_exn par ~loc name) in
     (* Every element is forced, as they must all be attrsets *)
     Value.to_list_exn par ~loc list
     |> Parallel.Arrays.Iarray.of_iarray
     |> Parallel.Arrays.Iarray.filter_map par ~f:(fun par elt ->
       let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc elt in
       Map.find_or_null attrs name)
     |> Parallel.Arrays.Iarray.to_iarray
     |> Value.List)
  ; (mk2 "concatMap"
     @@ fun par ~env ~loc #(f, list) ->
     let #((), list) =
       Parallel.fork_join2
         par
         (fun par -> Value.check_function_exn par ~loc f)
         (fun par -> Value.to_list_exn par ~loc list)
     in
     list
     |> Parallel.Sequence.of_iarray
     |> Parallel.Sequence.concat_map ~f:(fun par elt ->
       Parallel.Sequence.globalize
         (Eval.apply1 par ~env ~loc f elt
          |> Value.to_list_exn par ~loc
          |> Parallel.Sequence.of_iarray) [@nontail])
     |> Parallel.Sequence.to_iarray par
     |> Value.List)
  ; (mk2 "compareVersions"
     @@ strict2
     @@ fun par ~env:_ ~loc #(v1, v2) ->
     (* In order, so that the first argument's error takes precedence *)
     let v1 = Value.string_without_context_exn par ~loc v1 in
     let v2 = Value.string_without_context_exn par ~loc v2 in
     Value.of_int (Version.compare v1 v2))
  ; (mk1 "convertHash"
     @@ fun par ~env:_ ~loc args ->
     let args = Value.to_attrs_exn par ~loc args in
     let hash =
       Value.Attrs.find_exn args ~loc Ident.Predef.hash
       |> Value.string_without_context_exn par ~loc
     in
     let algorithm =
       match Map.find_or_null args.#attrs Ident.Predef.hash_algo with
       | This algorithm ->
         This
           (Value.string_without_context_exn par ~loc algorithm
            |> Nix_hash.Algorithm.parse_exn ~loc)
       | Null -> Null
     in
     let format =
       Value.Attrs.find_exn args ~loc Ident.Predef.to_hash_format
       |> Value.string_without_context_exn par ~loc
       |> Nix_hash.Format.parse_exn ~loc
     in
     let hash = Nix_hash.parse_exn ~loc hash ~algorithm in
     Value.String (Nix_hash.to_string hash format))
  ; (mk2 "concatStringsSep"
     @@ strict2
     @@ fun par ~env ~loc #(sep, list) ->
     (* The separator's context is included even if it isn't used *)
     let sep_context = Value.context sep in
     let sep = Value.string_exn par ~loc sep in
     let strings =
       list
       |> Value.to_list_exn par ~loc
       |> Parallel.Arrays.Iarray.of_iarray
       |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
         Eval.coerce_to_string_value
           par
           ~env
           ~loc
           ~kind:Value.Coercion_kind.for_string_interpolation
           elt)
       |> Parallel.Arrays.Iarray.to_iarray
     in
     let context =
       Iarray.fold strings ~init:sep_context ~f:(fun acc s ->
         String_context.union_or_null acc (Value.context s))
     in
     (* Copy the strings and separators into the result once *)
     let chars (v : Value.t) =
       match Value.string_or_null v with
       | This s -> s
       | Null -> assert false
     in
     let n = Iarray.length strings in
     let length =
       Iarray.fold
         strings
         ~init:(String.length sep * Int.max 0 (n - 1))
         ~f:(fun acc v -> acc + String.length (chars v))
     in
     let buf = Bytes.create length in
     let pos = ref 0 in
     let add s =
       Bytes.From_string.blit
         ~src:s
         ~src_pos:0
         ~dst:buf
         ~dst_pos:!pos
         ~len:(String.length s);
       pos := !pos + String.length s
     in
     Iarray.iteri strings ~f:(fun i v ->
       if i > 0 then add sep;
       add (chars v));
     Value.create_string_with_context
       (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf)
       context)
  ; ( Ident.of_string "currentSystem"
    , match Config.current_system with
      | This system -> String system
      | Null ->
        Value.thunk (fun _ ->
          Diagnostic.raise
            ~loc:Location.none
            "TODO: builtins.currentSystem isn't known for the platform nox was built for")
    )
  ; (mk2 "div" @@ strict2 @@ fun par ~env:_ ~loc #(a, b) -> Value.div par ~loc a b)
  ; (mk2 "deepSeq"
     @@ fun par ~env:_ ~loc #(first, second) ->
     ignore (Value.deep_force par ~loc first : Value.t);
     second)
  ; (mk2 "elem"
     @@ fun par ~env:_ ~loc #(x, list) ->
     (* TODO: Parallelism, as for [any] *)
     Value.of_bool
       (Iarray.exists (Value.to_list_exn par ~loc list) ~f:(fun elt ->
          Value.equal_or_same par ~loc x elt)))
  ; (mk2 "elemAt"
     @@ strict2
     @@ fun par ~env:_ ~loc #(list, index) ->
     let list = Value.to_list_exn par ~loc list in
     let index = Value.to_int_exn par ~loc index in
     let length = Iarray.length list in
     if index < 0 || index >= length
     then
       Diagnostic.raise
         ~loc
         [%string
           "'builtins.elemAt' called with index %{index#Int} on a list of size \
            %{length#Int}"]
     else Iarray.get list index)
  ; (mk2 "filter"
     @@ fun par ~env ~loc #(pred, list) ->
     let list = Value.to_list_exn par ~loc list in
     (* The predicate is only checked if there's something to apply it to *)
     if Iarray.is_empty list
     then List list
     else (
       Value.check_function_exn par ~loc pred;
       list
       |> Parallel.Arrays.Iarray.of_iarray
       |> Parallel.Arrays.Iarray.filter par ~f:(fun par elt ->
         Eval.apply1 par ~env ~loc pred elt |> Value.to_bool_exn par ~loc)
       |> Parallel.Arrays.Iarray.to_iarray
       |> Value.List))
  ; (mk2 "filterSource"
     @@ fun par ~env ~loc #(filter, path) ->
     let path = Eval.coerce_to_path par ~env ~loc path in
     Value.check_function_exn par ~loc filter;
     add_path
       par
       ~env
       ~loc
       ~name:Null
       ~method_:Nar
       ~filter:(This filter)
       ~hash:Null
       path [@nontail])
  ; (mk2 "findFile"
     @@ fun par ~env ~loc #(search_path, path) ->
     let entries = Search_path.of_value par ~env ~loc search_path in
     let path = Value.string_without_context_exn par ~loc path in
     match Search_path.lookup entries path with
     | Found path -> Value.Path path
     | Url { prefix = _; path = url } ->
       Diagnostic.raise
         ~loc
         [%string
           "TODO: search path entries that are URLs, like %{Diagnostic.quote url}, \
            aren't implemented"]
     | Not_found when String.is_prefix path ~prefix:"nix/" ->
       Value.Path
         (Corepkgs.path
            (* TODO: (String.chop_prefix_exn [@alloc stack]) *)
            ((String.drop_prefix [@alloc stack]) path (String.length "nix/")))
     | Not_found ->
       Diagnostic.raise
         ~catchable:true
         ~loc
         [%string
           "file %{Diagnostic.quote path} was not found in the search path (add it using \
            $NIX_PATH)"])
  ; (mk3 "foldl'"
     @@ fun par ~env ~loc #(op, nul, list) ->
     let #((), list) =
       Parallel.fork_join2
         par
         (fun par -> Value.check_function_exn par ~loc op)
         (fun par -> Value.to_list_exn par ~loc list)
     in
     (* Each step's result is forced before the next step, and so is [nul] if the list is
        empty *)
     Iarray.fold list ~init:nul ~f:(fun acc elt ->
       Eval.apply par ~env ~loc op (stack_ [: { global = acc }; { global = elt } :])
       |> Value.recursive_force par)
     |> Value.recursive_force par)
  ; (mk1 "fromJSON"
     @@ fun par ~env:_ ~loc arg ->
     From_json.from_json ~loc (Value.string_without_context_exn par ~loc arg))
  ; (mk1 "functionArgs"
     @@ fun par ~env ~loc arg ->
     match Value.recursive_force par arg with
     | Lambda { args; _ } ->
       (match Iarray.get args 0 with
        | Formals formals ->
          Attrs
            #{ attrs =
                 Iarray.fold
                   formals.formals
                   ~init:(Map.empty (module Ident))
                   ~f:(fun acc formal ->
                     Map.set
                       acc
                       ~key:formal.name
                       ~data:(Value.of_bool (Or_null.is_this formal.default)))
             ; origin = Formals formals
             }
        | Plain _ -> Value.empty_attrs)
       (* TODO: Are there builtins that have formals? *)
     | Builtin _ -> Value.empty_attrs
     | _ -> Diagnostic.raise ~loc "'functionArgs' requires a function")
  ; (mk2 "genList"
     @@ fun par ~env ~loc #(f, length) ->
     let #(length, f) =
       Parallel.fork_join2
         par
         (fun par -> Value.to_int_exn par ~loc length)
         (fun par -> Value.recursive_force par f)
     in
     if length < 0
     then Diagnostic.raise ~loc [%string "cannot create list of size %{length#Int}"];
     (* One context for all of the elements, so each element's closure captures only it
        and [i] *)
     let ctx = env, loc, f in
     Iarray.init length ~f:(fun i ->
       Value.thunk (fun par ->
         let env, loc, f = ctx in
         Eval.apply1 par ~env ~loc f (Value.of_int i)))
     |> Value.List)
  ; (mk1 "genericClosure"
     @@ fun par ~env ~loc args ->
     let args = Value.to_attrs_exn par ~loc args in
     let find_exn name = Value.Attrs.find_exn args ~loc name in
     let start_set = Value.to_list_exn par ~loc (find_exn Ident.Predef.start_set) in
     if Iarray.is_empty start_set
     then List start_set
     else (
       let operator = find_exn Ident.Predef.operator in
       Value.check_function_exn par ~loc operator;
       let key_of (par : Parallel.t @ local) elt =
         Value.Attrs.find_exn (Value.to_attrs_exn par ~loc elt) ~loc Ident.Predef.key
         |> Value.recursive_force par
       in
       let force_keys (par : Parallel.t @ local) elts =
         Iarray.iter elts ~f:(fun elt -> ignore (key_of par elt : Value.t)) [@nontail]
       in
       (* Elements are processed in the order they're found: the start set, then what
          [operator] returns for each new element of the start set, in order, and so on.
          So each step applies [operator] to the new elements found by the last, and
          forces the keys of what it returns, in parallel. Only finding which keys are new
          is sequential. *)
       let found = Vec.create () in
       (* Keys are the same if neither is less than the other. They've been forced, but
          any list elements are forced as they're compared. [Avltree] passes the new key
          second, and comparing it first means an error for incomparable keys gives the
          new key first. *)
       let seen = ref (Avltree.get_empty ()) in
       let add_new (par : Parallel.t @ local) elts =
         let compare a b = -Value.compare par ~loc b a in
         Iarray.iter elts ~f:(fun elt ->
           let added = ref false in
           seen
           := Avltree.add
                !seen
                ~replace:false
                ~compare
                ~added
                ~key:(key_of par elt)
                ~data:();
           if !added then Vec.push_back found elt)
         [@nontail]
       in
       let rec loop (par : Parallel.t @ local) ~level_start =
         let level_end = Vec.length found in
         if level_end > level_start
         then (
           (* What [operator] returns for each element is kept as it is, rather than
              copied into one array *)
           let results =
             Iarray.init (level_end - level_start) ~f:(fun i ->
               Vec.get found (level_start + i))
             |> Parallel.Arrays.Iarray.of_iarray
             |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
               let elts =
                 Eval.apply1 par ~env ~loc operator elt |> Value.to_list_exn par ~loc
               in
               force_keys par elts;
               elts)
             |> Parallel.Arrays.Iarray.to_iarray
           in
           Iarray.iter results ~f:(fun elts -> add_new par elts);
           loop par ~level_start:level_end)
       in
       Parallel.Arrays.Iarray.iter
         par
         (Parallel.Arrays.Iarray.of_iarray start_set)
         ~f:(fun par elt -> ignore (key_of par elt : Value.t));
       add_new par start_set;
       loop par ~level_start:0;
       List (Vec.to_iarray found)))
  ; (mk2 "getAttr"
     @@ fun par ~env:_ ~loc #(name, attrs) ->
     let #(name, attrs) =
       Parallel.fork_join2
         par
         (fun par -> Value.string_without_context_exn par ~loc name)
         (fun par -> Value.force_attrs_exn par ~loc attrs)
     in
     Value.Attrs.find_exn (Value.to_attrs_exn par ~loc attrs) ~loc (Ident.of_string name)
    )
  ; (mk1 "getContext"
     @@ fun par ~env:_ ~loc s ->
     let s = Value.recursive_force par s in
     let (_ : string) = Value.string_exn par ~loc s in
     match Value.context s with
     | Null -> Value.empty_attrs
     | This context ->
       let paths = String_context.by_path context in
       let info ({ path = _; opaque; drv_deep; outputs } : String_context.By_path.t) =
         let set present key data attrs =
           if present then Map.set attrs ~key ~data else attrs
         in
         let attrs =
           Ident.Map.empty
           |> set opaque Ident.Predef.path Value.True
           |> set drv_deep Ident.Predef.all_outputs Value.True
         in
         if Iarray.is_empty outputs
         then attrs
         else
           Map.set
             attrs
             ~key:Ident.Predef.outputs
             ~data:
               (Value.List (Iarray.map outputs ~f:(fun output -> Value.String output)))
       in
       (* Paths are in order, so the result is built from them directly *)
       Value.Attrs
         #{ origin = Unknown
          ; attrs =
              Ident.Map.of_increasing_iterator_unchecked
                ~len:(Iarray.length paths)
                ~f:(fun n ->
                  let (by_path : String_context.By_path.t) = Iarray.get paths n in
                  ( Ident.of_string (Store_path.to_string by_path.path)
                  , Value.Attrs #{ origin = Unknown; attrs = info by_path } ))
          })
  ; (mk1 "getEnv"
     @@ fun par ~env:_ ~loc name ->
     (* An unset variable is the same as an empty one *)
     Value.String
       (Sys.getenv (Value.string_without_context_exn par ~loc name)
        |> Option.value ~default:""))
  ; (mk2 "groupBy"
     @@ fun par ~env ~loc #(f, list) ->
     let #((), list) =
       Parallel.fork_join2
         par
         (fun par -> Value.check_function_exn par ~loc f)
         (fun par -> Value.to_list_exn par ~loc list)
     in
     let names =
       list
       |> Parallel.Arrays.Iarray.of_iarray
       |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
         Eval.apply1 par ~env ~loc f elt
         |> Value.string_without_context_exn par ~loc
         |> Ident.of_string)
       |> Parallel.Arrays.Iarray.to_iarray
     in
     let groups =
       Iarray.foldi
         list
         ~init:(Map.empty (module Ident))
         ~f:(fun i groups elt -> Map.add_multi groups ~key:(Iarray.get names i) ~data:elt)
     in
     (* [add_multi] puts each element at the front of its group *)
     Value.Attrs
       #{ origin = Unknown
        ; attrs = Map.map groups ~f:(fun elts -> Value.List (Iarray.of_list_rev elts))
        })
  ; (mk2 "hasAttr"
     @@ strict2
     @@ fun par ~env:_ ~loc #(name, attrs) ->
     let name = Value.string_without_context_exn par ~loc name in
     let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc attrs in
     (* TODO: [Ident.of_string] interns [name] even if it isn't an attribute, so checking
        for many different missing names grows the intern table forever. A lookup that
        doesn't intern would avoid that. *)
     Value.of_bool (Map.mem attrs (Ident.of_string name)))
  ; (mk1 "hasContext"
     @@ fun par ~env:_ ~loc s ->
     let s = Value.recursive_force par s in
     Value.check_string_exn par ~loc s;
     Value.of_bool
       (match Value.context s with
        | Null -> false
        | This _ -> true))
  ; (mk2 "hashString"
     @@ strict2
     @@ fun par ~env:_ ~loc #(algorithm, s) ->
     let algorithm =
       Value.string_without_context_exn par ~loc algorithm
       |> Nix_hash.Algorithm.parse_exn ~loc
     in
     let s = Value.string_exn par ~loc s in
     Value.String (Nix_hash.to_string (Nix_hash.digest_string algorithm s) Base16))
  ; (mk1 "head"
     @@ fun par ~env:_ ~loc list ->
     let list = Value.to_list_exn par ~loc list in
     if Iarray.is_empty list
     then Diagnostic.raise ~loc "'builtins.head' called on an empty list"
     else Iarray.get list 0)
  ; (mk2 "intersectAttrs"
     @@ strict2
     @@ fun par ~env:_ ~loc #(left, right) ->
     (* [right]'s attributes whose names are in [left]. This takes time in proportion to
        the smaller one, since subtrees without matches aren't traversed, and the other
        can be much bigger, as in nixpkgs' [callPackage], which intersects a function's
        arguments with every package. *)
     let #{ Value.Attrs.attrs = left; origin = _ } = Value.to_attrs_exn par ~loc left in
     let #{ Value.Attrs.attrs = right; origin } = Value.to_attrs_exn par ~loc right in
     Value.Attrs
       #{ attrs = Map.merge_by_case left right ~first:Drop ~second:Drop ~both:Keep_second
        ; origin
        })
  ; type_check "isAttrs" (function
      | Attrs _ -> true
      | _ -> false)
  ; type_check "isBool" (function
      | True | False -> true
      | _ -> false)
  ; type_check "isFloat" (function
      | Float _ -> true
      | _ -> false)
  ; (* Partially applied builtins are lambdas. A set with [__functor] can be called, but
       isn't a function. *)
    type_check "isFunction" (function
      | Lambda _ | Builtin _ -> true
      | _ -> false)
  ; type_check "isInt" (function
      | Integer _ -> true
      | _ -> false)
  ; type_check "isList" (function
      | List _ -> true
      | _ -> false)
  ; type_check "isPath" (function
      | Path _ -> true
      | _ -> false)
  ; type_check "isString" Value.is_string
  ; (mk1 "length"
     @@ fun par ~env:_ ~loc list ->
     Value.of_int (Iarray.length (Value.to_list_exn par ~loc list)))
  ; (* The version of the language, as of the nix whose behaviour we implement *)
    Ident.of_string "langVersion", Value.of_int 6
  ; (mk2 "lessThan"
     @@ strict2
     @@ fun par ~env ~loc #(x, y) -> Value.of_bool (Value.less_than par ~loc x y))
  ; (mk1 "listToAttrs"
     @@ fun par ~env:_ ~loc list ->
     let attr_exn attrs name =
       Value.Attrs.find_exn
         ~notes:[ "in a {name=...; value=...;} pair" ]
         attrs
         ~loc
         (Ident.of_string name)
     in
     let list = Value.to_list_exn par ~loc list in
     (* Every element, and its name, is needed *)
     let names =
       list
       |> Parallel.Arrays.Iarray.of_iarray
       |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
         Ident.of_string
           (Value.string_without_context_exn
              par
              ~loc
              (attr_exn (Value.to_attrs_exn par ~loc elt) "name")))
       |> Parallel.Arrays.Iarray.to_iarray
     in
     let origin = list_to_attrs_origin par ~loc list ~names in
     (* The first element with a name wins, and later ones don't need a value *)
     Value.Attrs
       #{ origin
        ; attrs =
            Iarray.foldi
              list
              ~init:(Map.empty (module Ident))
              ~f:(fun i result elt ->
                let name = Iarray.get names i in
                if Map.mem result name
                then result
                else
                  (* Already forced, above *)
                  Map.set
                    result
                    ~key:name
                    ~data:(attr_exn (Value.to_attrs_exn par ~loc elt) "value"))
        })
  ; (mk2 "mapAttrs"
     @@ fun par ~env ~loc #(f, attrs) ->
     let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc attrs in
     Value.Attrs
       #{ origin = Unknown
        ; attrs =
            (* TODO: evaluate whether parallelism helps here *)
            (let ctx = env, loc, f in
             Map.mapi attrs ~f:(fun ~key ~data ->
               Value.thunk (fun par ->
                 let env, loc, f = ctx in
                 Eval.apply
                   par
                   ~env
                   ~loc
                   f
                   (stack_
                     [: { global = Value.String (Ident.name key) }; { global = data } :])
                 [@nontail])))
        })
  ; Ident.of_string "nixPath", Search_path.to_value Search_path.from_environment
  ; (* The version of nix whose behaviour we implement *)
    Ident.of_string "nixVersion", String "2.34.9"
  ; (mk1 "parseDrvName"
     @@ fun par ~env:_ ~loc s ->
     let s = Value.string_without_context_exn par ~loc s in
     (* The version starts after the first [-] that isn't followed by a letter. A [-] at
        the end of the string doesn't count. *)
     let rec version_dash pos =
       match String.index_from s pos '-' with
       | None -> Null
       | Some i when i + 1 >= String.length s -> Null
       | Some i ->
         if Char.is_alpha (String.unsafe_get s (i + 1))
         then version_dash (i + 1)
         else This i
     in
     let #(name, version) =
       match version_dash 0 with
       | Null -> #(s, "")
       | This i -> #(String.prefix s i, String.drop_prefix s (i + 1))
     in
     Value.Attrs
       #{ origin = Unknown
        ; attrs =
            Ident.Map.of_alist_exn
              [ Ident.Predef.name, Value.String name
              ; Ident.Predef.version, Value.String version
              ]
        })
  ; (mk2 "partition"
     @@ strict2
     @@ fun par ~env ~loc #(pred, list) ->
     let list = Value.to_list_exn par ~loc list in
     (* The predicate is applied to the elements in parallel, and then they're split in
        order, so that each list is in the original order *)
     let results =
       list
       |> Parallel.Arrays.Iarray.of_iarray
       |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
         Eval.apply1 par ~env ~loc pred elt |> Value.to_bool_exn par ~loc)
       |> Parallel.Arrays.Iarray.to_iarray
     in
     let trues = Iarray.filteri list ~f:(fun i _ -> Iarray.get results i) in
     let falses = Iarray.filteri list ~f:(fun i _ -> not (Iarray.get results i)) in
     Value.Attrs
       #{ origin = Unknown
        ; attrs =
            Ident.Map.of_alist_exn
              [ Ident.Predef.right, Value.List trues
              ; Ident.Predef.wrong, Value.List falses
              ]
        })
  ; (mk1 "path"
     @@ fun par ~env ~loc args ->
     let #{ Value.Attrs.attrs; origin = _ } = Value.to_attrs_exn par ~loc args in
     Map.iter_keys attrs ~f:(fun key ->
       match Ident.name key with
       | "path" | "name" | "filter" | "recursive" | "sha256" -> ()
       | name ->
         Diagnostic.raise
           ~loc
           [%string "unsupported argument '%{name}' to 'builtins.path'"]);
     let find name = Map.find_or_null attrs (Ident.of_string name) in
     let path =
       match find "path" with
       | This path -> Eval.coerce_to_path par ~env ~loc path
       | Null ->
         Diagnostic.raise
           ~loc
           "missing required 'path' attribute in the first argument to 'builtins.path'"
     in
     let name =
       match find "name" with
       | This name -> Value.string_without_context_exn par ~loc name
       | Null -> ""
     in
     let name = if String.is_empty name then Null else This name in
     let filter =
       match find "filter" with
       | This filter ->
         Value.check_function_exn par ~loc filter;
         This filter
       | Null -> Null
     in
     let method_ : Derivation.Method.t =
       match find "recursive" with
       | This recursive when not (Value.to_bool_exn par ~loc recursive) -> Flat
       | _ -> Nar
     in
     let hash =
       match find "sha256" with
       | Null -> Null
       | This sha256 ->
         (match Value.string_without_context_exn par ~loc sha256 with
          (* An empty hash is one that isn't known yet *)
          | "" -> This (Nix_hash.zero Sha256)
          | sha256 -> This (Nix_hash.parse_exn ~loc sha256 ~algorithm:(This Sha256)))
     in
     add_path par ~env ~loc ~name ~method_ ~filter ~hash path [@nontail])
  ; (mk1 "pathExists"
     @@ fun par ~env ~loc arg ->
     let path = Eval.coerce_to_path par ~env ~loc arg in
     (* A string ending in [/] or [/.] has to be a directory *)
     let must_be_dir =
       match Value.string_or_null (Value.recursive_force par arg) with
       | This s -> String.is_suffix s ~suffix:"/" || String.is_suffix s ~suffix:"/."
       | Null -> false
     in
     (* Symlinks are followed only for a directory, so a broken symlink exists *)
     let path_string = File_path.Absolute.to_string path in
     match
       if must_be_dir then Core_unix.stat path_string else Core_unix.lstat path_string
     with
     | { st_kind = S_DIR; _ } -> True
     | _ -> Value.of_bool (not must_be_dir)
     | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> False
     | exception Core_unix.Unix_error (error, _, _) ->
       Diagnostic.raise
         ~loc
         [%string
           "getting status of %{Diagnostic.quote path_string}: %{Core_unix.Error.message \
            error}"])
  ; (mk1 "readDir"
     @@ fun par ~env ~loc arg ->
     (* Each entry's name and kind. Symlinks in the path are followed, but not the
        entries. *)
     let path =
       Filesystem.resolve_symlinks ~loc (Eval.coerce_to_path par ~env ~loc arg)
     in
     Value.Attrs
       #{ origin = Unknown
        ; attrs =
            Filesystem.read_directory ~loc path
            |> List.map ~f:(fun (name, kind) ->
              Ident.of_string name, Value.String (Filesystem.Entry_kind.to_string kind))
            |> Ident.Map.of_alist_exn
        })
  ; (mk1 "readFile"
     @@ fun par ~env ~loc arg ->
     let path =
       Filesystem.resolve_symlinks ~loc (Eval.coerce_to_path par ~env ~loc arg)
     in
     let contents = Filesystem.read_file ~loc path in
     if String.mem contents '\000'
     then
       Diagnostic.raise
         ~loc
         [%string
           "the contents of the file %{Diagnostic.quote (File_path.Absolute.to_string \
            path)} cannot be represented as a Nix string"];
     (* TODO: Nix gives a file in the store the context of the store paths it refers to,
        which needs the store's references *)
     Value.String contents)
  ; (mk3 "replaceStrings"
     @@ fun par ~env:_ ~loc #(from, to_, s) ->
     let #(from, to_, s) =
       Parallel.fork_join3
         par
         (fun par ->
           Value.to_list_exn par ~loc from
           |> Parallel.Arrays.Iarray.of_iarray
           |> Parallel.Arrays.Iarray.map par ~f:(fun par from ->
             Value.string_exn par ~loc from)
           |> Parallel.Arrays.Iarray.to_iarray)
         (fun par -> Value.to_list_exn par ~loc to_)
         (fun par -> Value.recursive_force par s)
     in
     let s_context = Value.context s in
     let s = Value.string_exn par ~loc s in
     if Iarray.length from <> Iarray.length to_
     then
       Diagnostic.raise
         ~loc
         "'from' and 'to' arguments passed to builtins.replaceStrings have different \
          lengths";
     let buf = Buffer.create (String.length s) in
     (* The result's context is the string's, and those of the replacements used *)
     let context = Replace_strings.loop par ~loc s ~from ~to_ buf 0 s_context in
     Value.create_string_with_context (Buffer.contents buf) context)
  ; (mk2 "seq"
     @@ fun par ~env:_ ~loc:_ #(first, second) ->
     ignore (Value.recursive_force par first : Value.t);
     second)
  ; (mk2 "sort"
     @@ fun par ~env ~loc #(less_than, list) ->
     let list = Value.to_list_exn par ~loc list in
     if Iarray.is_empty list
     then List list
     else (
       (* Every element is forced, even if there's nothing to compare it with *)
       let #((), list) =
         Parallel.fork_join2
           par
           (fun par -> Value.check_function_exn par ~loc less_than)
           (fun par ->
             list
             |> Parallel.Arrays.Iarray.of_iarray
             |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
               { global = Value.recursive_force par elt }))
       in
       (* [stable_sort] only checks whether [compare a b > 0], so that's all [compare]
          works out, with one call to [less_than] *)
       list
       |> Parallel.Arrays.Iarray.stable_sort par ~compare:(fun par a b ->
         if Eval.apply par ~env ~loc less_than (stack_ [: b; a :])
            |> Value.to_bool_exn par ~loc
         then 1
         else 0)
       |> Parallel.Arrays.Iarray.to_iarray
       |> Iarray.map ~f:(fun { global } -> global)
       |> Value.List))
  ; (mk2 "match"
     @@ strict2
     @@ fun par ~env:_ ~loc #(regex, s) ->
     let regex = Regex.of_value_exn par ~loc regex in
     match Regex.match_whole regex (Value.string_exn par ~loc s) with
     | Null -> Value.Null
     | This groups -> Regex.groups_to_value groups)
  ; (mk2 "split"
     @@ fun par ~env:_ ~loc #(regex, s) ->
     let regex = Regex.of_value_exn par ~loc regex in
     Regex.split regex (Value.string_exn par ~loc s))
  ; (mk1 "splitVersion"
     @@ fun par ~env:_ ~loc v ->
     let version = Value.string_without_context_exn par ~loc v in
     (* Up to the first empty component, which is only at the end *)
     let rec components pos acc =
       let #(start, stop) = Version.next_component version pos in
       if start = stop
       then acc
       else
         components
           stop
           (Value.String (String.sub version ~pos:start ~len:(stop - start)) :: acc)
     in
     Value.List (Iarray.of_list_rev (components 0 [])))
  ; Ident.of_string "storeDir", String Store_path.store_dir
  ; (mk1 "storePath"
     @@ fun par ~env ~loc arg ->
     let #(path, context) = Eval.coerce_to_path_with_context par ~env ~loc arg in
     (* Symlinks are resolved, unless the path is itself a store path *)
     let path =
       match Store_path.parse (File_path.Absolute.to_string path) with
       | This (_ : Store_path.t) -> path
       | Null -> Filesystem.resolve_symlinks ~loc path
     in
     let path = File_path.Absolute.to_string path in
     match Store_path.containing path with
     | Null ->
       Diagnostic.raise
         ~loc
         (if String.is_prefix path ~prefix:(Store_path.store_dir ^ "/")
          then [%string "path '%{path}' is not a valid store path"]
          else [%string "path '%{path}' is not in the Nix store"])
     | This store_path ->
       (* The string is the whole path, and refers to the store path that it's in *)
       Value.create_string_with_context
         path
         (String_context.union_or_null
            context
            (String_context.of_list [ Opaque { path = store_path } ])))
  ; (mk1 "stringLength"
     @@ fun par ~env ~loc s ->
     Eval.coerce_to_string
       par
       ~env
       ~loc
       ~kind:Value.Coercion_kind.for_string_interpolation
       s
     |> String.length
     |> I64.of_int
     |> Value.Integer)
  ; (mk2 "sub" @@ strict2 @@ fun par ~env:_ ~loc #(a, b) -> Value.minus par ~loc a b)
  ; (mk3 "substring"
     @@ fun par ~env ~loc #(start, len, s) : Value.t ->
     let #(start, len, s) =
       Parallel.fork_join3
         par
         (fun par ->
           let start = Value.to_int_exn par ~loc start in
           if start < 0
           then Diagnostic.raise ~loc "negative start position in 'substring'";
           start)
         (fun par -> Value.to_int_exn par ~loc len)
         (fun par ->
           let #(s, context) =
             Eval.coerce_to_string_with_context
               par
               ~env
               ~loc
               ~kind:Value.Coercion_kind.for_string_interpolation
               s
           in
           ((s, context) : string * String_context.t or_null))
     in
     let s, context = s in
     (* The context is kept, even if the result is empty *)
     if start >= String.length s
     then Value.create_string_with_context "" context
     else (
       (* A negative length means "to the end of the string" *)
       let rest = String.length s - start in
       let len = if len < 0 then rest else Int.min len rest in
       Value.create_string_with_context (String.sub s ~pos:start ~len) context))
  ; (mk1 "tail"
     @@ fun par ~env:_ ~loc list ->
     let list = Value.to_list_exn par ~loc list in
     if Iarray.is_empty list
     then Diagnostic.raise ~loc "'builtins.tail' called on an empty list"
     else List (Iarray.sub list ~pos:1 ~len:(Iarray.length list - 1)))
  ; (mk1 "toJSON"
     @@ fun par ~env ~loc v ->
     let #(json, context) = To_json.to_json par ~env ~loc v in
     Value.create_string_with_context json context)
  ; (mk2 "toFile"
     @@ strict2
     @@ fun par ~env ~loc #(name, contents) ->
     let name = Value.string_without_context_exn par ~loc name in
     let string = Value.string_exn par ~loc contents in
     (* The file can refer to store paths, but not to derivations, since then the file
        would depend on a build *)
     let references =
       match Value.context contents with
       | Null -> [::]
       | This context ->
         (* Sorted, since the elements are, and they can only be [Opaque] *)
         Iarray.map (String_context.elements context) ~f:(fun element ->
           let not_a_path encoded =
             Diagnostic.raise
               ~loc
               [%string
                 "files created by builtins.toFile may not reference derivations, but \
                  %{name} references %{encoded}"]
           in
           match element with
           | Opaque { path } -> path
           | Drv_deep { drv_path } -> not_a_path ("=" ^ Store_path.base_name drv_path)
           | Built { drv_path; output } ->
             not_a_path [%string "!%{output}!%{Store_path.base_name drv_path}"])
     in
     let path = Store.add_text (Env.store env) ~loc ~name ~contents:string ~references in
     Value.create_string_with_context
       (Store_path.to_string path)
       (String_context.of_list [ Opaque { path } ]))
  ; (mk2 "trace"
     @@ fun par ~env:_ ~loc:_ #(message, v) ->
     let message =
       let message = Value.recursive_force par message in
       match Value.string_or_null message with
       | This s -> s
       | Null -> Value.describe message
     in
     if Dynamic.get print_traces
     then (
       Out_channel.output_string stderr [%string "trace: %{message}\n"];
       Out_channel.flush stderr);
     Value.recursive_force par v)
  ; (mk1 "tryEval"
     @@ fun par ~env:_ ~loc:_ v ->
     (* TODO: This doesn't always return when the evaluation would. When a catchable error
        is raised in one branch of a [Parallel.fork_join*], such as the left operand of
        [+], the fork-join waits for the other branches before re-raising it, so if one of
        them doesn't terminate, neither does [tryEval]. Fixing this needs cancellation in
        [Parallel]. *)
     let success, value =
       match Value.recursive_force par v with
       | v -> true, v
       | exception Diagnostic.Error { catchable = true; _ } -> false, Value.False
     in
     Value.Attrs
       #{ origin = Unknown
        ; attrs =
            Ident.Map.of_alist_exn
              [ Ident.Predef.success, Value.of_bool success; Ident.Predef.value, value ]
        })
  ; (mk1 "typeOf"
     @@ fun par ~env:_ ~loc:_ v ->
     Value.String
       (match Value.recursive_force par v with
        | Integer _ -> "int"
        | True | False -> "bool"
        | String _ | String_with_context _ -> "string"
        | Path _ -> "path"
        | Null -> "null"
        | Attrs _ -> "set"
        | List _ -> "list"
        | Lambda _ | Builtin _ -> "lambda"
        | Float _ -> "float"
        | Thunk _ -> assert false))
  ; (mk1 "unsafeDiscardOutputDependency"
     @@ fun par ~env ~loc s ->
     (* Depend on a derivation's file, rather than on all of its outputs *)
     let #(s, context) =
       Eval.coerce_to_string_with_context
         par
         ~env
         ~loc
         ~kind:Value.Coercion_kind.for_string_interpolation
         s
     in
     let context =
       match context with
       | Null -> Null
       | This context ->
         let elements = String_context.elements context in
         if not
              (Iarray.exists elements ~f:(function
                | Drv_deep _ -> true
                | Opaque _ | Built _ -> false))
         then This context
         else
           Iarray.fold_right elements ~init:[] ~f:(fun element acc ->
             (match (element : String_context.Element.t) with
              | Drv_deep { drv_path } -> String_context.Element.Opaque { path = drv_path }
              | Opaque _ | Built _ -> element)
             :: acc) (* TODO: Remove intermediary list *)
           |> String_context.of_list
     in
     Value.create_string_with_context s context)
  ; (mk1 "unsafeDiscardStringContext"
     @@ fun par ~env ~loc s ->
     Value.String
       (Eval.coerce_to_string
          par
          ~env
          ~loc
          ~kind:Value.Coercion_kind.for_string_interpolation
          s))
  ; (mk2 "unsafeGetAttrPos"
     @@ strict2
     @@ fun par ~env:_ ~loc #(name, set) ->
     let name = Value.string_without_context_exn par ~loc name in
     let set = Value.to_attrs_exn par ~loc set in
     match Value.Attrs.location set (Ident.of_string name) with
     | Null -> Value.Null
     | This location ->
       (match Location.file location with
        (* Like Nix, attributes that aren't defined in a file have no position *)
        | Null -> Value.Null
        | This file ->
          let line, column = Location.start_line_and_column location in
          Value.Attrs
            (Value.Attrs.of_alist_exn
               [ Ident.Predef.column, Value.of_int column
               ; Ident.Predef.file, Value.String (File_path.Absolute.to_string file)
               ; Ident.Predef.line, Value.of_int line
               ])))
  ]
  @ toplevel_builtins
  |> Value.Attrs.of_alist_exn
  |> Value.Attrs
;;

(* [<foo>] desugars to [__findFile __nixPath "foo"], so these are in scope as well. TODO:
   Every builtin that isn't in [toplevel_builtins] should be in scope with a [__] prefix. *)
let underscore_builtins =
  match builtins with
  | Attrs #{ attrs; origin = _ } ->
    List.map [ "findFile"; "nixPath" ] ~f:(fun name ->
      Ident.of_string ("__" ^ name), Map.find_exn attrs (Ident.of_string name))
  | _ -> assert false
;;

let toplevel =
  Ident.Id_table.of_alist_exn
    ((Ident.of_string "builtins", builtins) :: (toplevel_builtins @ underscore_builtins))
;;

let add_to_env env = Env.with_toplevel env toplevel
