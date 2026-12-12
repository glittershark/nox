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

let string_exn par ~loc (v : Value.t) =
  match Value.recursive_force par v with
  | String s -> s
  | v -> Value.type_error ~loc ~expected:"a string" v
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

(* A port of [compareVersions] from nix's libstore/names.cc *)
module Version = struct
  (* The next component of [s] starting at [pos], and the position after it. Components
     are separated by [.] and [-], and also split between digits and non-digits. *)
  let next_component s pos =
    let len = String.length s in
    let is_sep c = Char.equal c '.' || Char.equal c '-' in
    let rec skip_while pos ~f =
      if pos < len && f s.[pos] then skip_while (pos + 1) ~f else pos
    in
    let start = skip_while pos ~f:is_sep in
    let stop =
      if start >= len
      then start
      else if Char.is_digit s.[start]
      then skip_while start ~f:Char.is_digit
      else skip_while start ~f:(fun c -> not (Char.is_digit c || is_sep c))
    in
    String.sub s ~pos:start ~len:(stop - start), stop
  ;;

  (* Nix parses numeric components as a C++ [int], so ones which don't fit are compared as
     strings *)
  let to_number c =
    if String.is_empty c || not (String.for_all c ~f:Char.is_digit)
    then None
    else (
      match Int.of_string_opt c with
      | Some n when n <= Int32.(to_int_exn max_value) -> Some n
      | _ -> None)
  ;;

  let component_less c1 c2 =
    match to_number c1, to_number c2 with
    | Some n1, Some n2 -> n1 < n2
    | _, Some _ when String.is_empty c1 -> true
    | _ when String.equal c1 "pre" && not (String.equal c2 "pre") -> true
    | _ when String.equal c2 "pre" -> false
    (* Assume that [2.3a] < [2.3.1] *)
    | _, Some _ -> true
    | Some _, _ -> false
    | None, None -> String.( < ) c1 c2
  ;;

  let compare v1 v2 =
    let rec loop p1 p2 =
      if p1 >= String.length v1 && p2 >= String.length v2
      then 0
      else (
        let c1, p1 = next_component v1 p1 in
        let c2, p2 = next_component v2 p2 in
        if component_less c1 c2
        then -1
        else if component_less c2 c1
        then 1
        else loop p1 p2)
    in
    loop 0 0
  ;;
end

let import = ref { portable = (fun _ _ -> assert false) }

module Private = struct
  let set_import f = import := { portable = f }
end

(* SAFETY: This ref is not changed after toplevel initialization *)
let import par path = !(Obj.magic_uncontended import).portable par path

(* A builtin like [isList], which says whether its argument has a particular type *)
let type_check name (has_type : Value.t -> bool) =
  mk1 name
  @@ fun par ~env:_ ~loc:_ v -> Value.Bool (has_type (Value.recursive_force par v))
;;

let toplevel_builtins =
  [ (mk1 "baseNameOf"
     @@ fun par ~env ~loc v ->
     Eval.coerce_to_string
       par
       ~env
       ~loc
       ~kind:Value.Coercion_kind.without_importing_paths
       v
     |> base_name_of
     |> Value.String)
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
     Value.String
       (Eval.coerce_to_string par ~env ~loc ~kind:Value.Coercion_kind.for_to_string v))
  ; Ident.of_string "true", Value.Bool true
  ; Ident.of_string "false", Bool false
  ; Ident.of_string "null", Null
  ; (mk1 "import"
     @@ fun par ~env ~loc arg ->
     let path = Value.to_path_exn par ~loc arg in
     match import par path with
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
     l
     |> Value.to_list_exn par ~loc
     |> Iarray.map ~f:(fun elt ->
       Value.thunk (fun par -> Eval.apply par ~env ~loc f [: elt :]))
     |> Value.List)
  ; (mk2 "removeAttrs"
     @@ fun par ~env ~loc #(set, list) ->
     let #(attrs, list) =
       Parallel.fork_join2
         par
         (fun par -> Value.to_attrs_exn par ~loc set)
         (fun par ->
           Value.to_list_exn par ~loc list
           |> Parallel.Arrays.Iarray.of_iarray
           |> Parallel.Arrays.Iarray.map par ~f:(fun par v ->
             Eval.coerce_to_string
               par
               ~env
               ~loc
               ~kind:{ strong = false; import_paths = false }
               v
             |> Ident.of_string)
           |> Parallel.Arrays.Iarray.to_iarray)
     in
     Attrs
       { attrs =
           Iarray.fold list ~init:attrs.attrs ~f:(fun set attr -> Map.remove set attr)
       })
  ]
;;

let builtins =
  [ (mk2 "addErrorContext"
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
     Bool
       (Iarray.for_all (Value.to_list_exn par ~loc list) ~f:(fun elt ->
          Eval.apply par ~env ~loc pred [: elt :] |> Value.to_bool_exn par ~loc)))
  ; (mk2 "any"
     @@ fun par ~env ~loc #(pred, list) ->
     Value.check_function_exn par ~loc pred;
     (* TODO: Parallelism, as for [all] *)
     Bool
       (Iarray.exists (Value.to_list_exn par ~loc list) ~f:(fun elt ->
          Eval.apply par ~env ~loc pred [: elt :] |> Value.to_bool_exn par ~loc)))
  ; (mk1 "attrNames"
     @@ fun par ~env:_ ~loc attrs ->
     let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc attrs in
     Map.keys attrs
     |> Iarray.of_list_map ~f:(fun name -> Value.String (Ident.name name))
     |> Value.List)
  ; (mk1 "attrValues"
     @@ fun par ~env:_ ~loc attrs ->
     let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc attrs in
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
     let name = Ident.of_string (string_exn par ~loc name) in
     (* Every element is forced, as they must all be attrsets *)
     Value.to_list_exn par ~loc list
     |> Parallel.Arrays.Iarray.of_iarray
     |> Parallel.Arrays.Iarray.filter_map par ~f:(fun par elt ->
       let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc elt in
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
         (Eval.apply par ~env ~loc f [: elt :]
          |> Value.to_list_exn par ~loc
          |> Parallel.Sequence.of_iarray) [@nontail])
     |> Parallel.Sequence.to_iarray par
     |> Value.List)
  ; (mk2 "compareVersions"
     @@ strict2
     @@ fun par ~env:_ ~loc #(v1, v2) ->
     (* In order, so that the first argument's error takes precedence *)
     let v1 = string_exn par ~loc v1 in
     let v2 = string_exn par ~loc v2 in
     Value.Integer (I64.of_int (Version.compare v1 v2)))
  ; (mk2 "concatStringsSep"
     @@ strict2
     @@ fun par ~env ~loc #(sep, list) ->
     let sep = string_exn par ~loc sep in
     list
     |> Value.to_list_exn par ~loc
     |> Parallel.Arrays.Iarray.of_iarray
     |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
       Eval.coerce_to_string
         par
         ~env
         ~loc
         ~kind:Value.Coercion_kind.for_string_interpolation
         elt)
     |> Parallel.Arrays.Iarray.to_iarray
     |> Iarray.to_list
     |> String.concat ~sep
     |> Value.String)
  ; ( Ident.of_string "currentSystem"
    , match Config.current_system with
      | This system -> String system
      | Null ->
        Value.thunk (fun _ ->
          Diagnostic.raise
            ~loc:Location.none
            "TODO: builtins.currentSystem isn't known for the platform nox was built for")
    )
  ; (mk2 "elem"
     @@ fun par ~env:_ ~loc #(x, list) ->
     (* TODO: Parallelism, as for [any] *)
     Bool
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
         Eval.apply par ~env ~loc pred [: elt :] |> Value.to_bool_exn par ~loc)
       |> Parallel.Arrays.Iarray.to_iarray
       |> Value.List))
  ; (mk2 "findFile"
     @@ fun par ~env ~loc #(search_path, path) ->
     let entries = Search_path.of_value par ~env ~loc search_path in
     let path = string_exn par ~loc path in
     match Search_path.lookup entries path with
     | Found path -> Value.Path path
     | Url { prefix = _; path = url } ->
       Diagnostic.raise
         ~loc
         [%string
           "TODO: search path entries that are URLs, like %{Diagnostic.quote url}, \
            aren't implemented"]
     | Not_found when String.is_prefix path ~prefix:"nix/" ->
       Diagnostic.raise
         ~loc
         [%string
           "TODO: the built-in files in <nix/...>, like %{Diagnostic.quote path}, aren't \
            implemented"]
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
       Eval.apply par ~env ~loc op [: acc; elt :] |> Value.recursive_force par)
     |> Value.recursive_force par)
  ; (mk1 "functionArgs"
     @@ fun par ~env ~loc arg ->
     match Value.recursive_force par arg with
     | Lambda { args; _ } ->
       (match Iarray.get args 0 with
        | Formals { formals; _ } ->
          Attrs
            (Iarray.fold
               formals
               ~init:(Value.Attrs.get_empty ())
               ~f:(fun acc { name; default } ->
                 { attrs =
                     Map.set
                       acc.attrs
                       ~key:name
                       ~data:(Value.Bool (Or_null.is_this default))
                 }))
        | Plain _ -> Attrs Value.Attrs.empty)
       (* TODO: Are there builtins that have formals? *)
     | Builtin _ -> Attrs Value.Attrs.empty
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
     Iarray.init length ~f:(fun i ->
       Value.thunk (fun par ->
         Eval.apply par ~env ~loc f [: Value.Integer (I64.of_int i) :]))
     |> Value.List)
  ; (mk1 "genericClosure"
     @@ fun par ~env ~loc args ->
     let args = Value.to_attrs_exn par ~loc args in
     let find_exn name = Value.Attrs.find_exn args ~loc (Ident.of_string name) in
     let start_set = Value.to_list_exn par ~loc (find_exn "startSet") in
     if Iarray.is_empty start_set
     then List start_set
     else (
       let operator = find_exn "operator" in
       Value.check_function_exn par ~loc operator;
       let key = Ident.of_string "key" in
       let key_of (par : Parallel.t @ local) elt =
         Value.Attrs.find_exn (Value.to_attrs_exn par ~loc elt) ~loc key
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
                 Eval.apply par ~env ~loc operator [: elt :] |> Value.to_list_exn par ~loc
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
  ; (mk1 "getEnv"
     @@ fun par ~env:_ ~loc name ->
     (* An unset variable is the same as an empty one *)
     Value.String (Sys.getenv (string_exn par ~loc name) |> Option.value ~default:""))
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
         Eval.apply par ~env ~loc f [: elt :] |> string_exn par ~loc |> Ident.of_string)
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
       { attrs = Map.map groups ~f:(fun elts -> Value.List (Iarray.of_list_rev elts)) })
  ; (mk2 "hasAttr"
     @@ strict2
     @@ fun par ~env:_ ~loc #(name, attrs) ->
     let name = string_exn par ~loc name in
     let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc attrs in
     (* TODO: [Ident.of_string] interns [name] even if it isn't an attribute, so checking
        for many different missing names grows the intern table forever. A lookup that
        doesn't intern would avoid that. *)
     Value.Bool (Map.mem attrs (Ident.of_string name)))
  ; (mk1 "head"
     @@ fun par ~env:_ ~loc list ->
     let list = Value.to_list_exn par ~loc list in
     if Iarray.is_empty list
     then Diagnostic.raise ~loc "'builtins.head' called on an empty list"
     else Iarray.get list 0)
  ; type_check "isAttrs" (function
      | Attrs _ -> true
      | _ -> false)
  ; type_check "isBool" (function
      | Bool _ -> true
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
  ; type_check "isString" (function
      | String _ -> true
      | _ -> false)
  ; (mk1 "length"
     @@ fun par ~env:_ ~loc list ->
     Value.Integer (I64.of_int (Iarray.length (Value.to_list_exn par ~loc list))))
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
           (string_exn par ~loc (attr_exn (Value.to_attrs_exn par ~loc elt) "name")))
       |> Parallel.Arrays.Iarray.to_iarray
     in
     (* The first element with a name wins, and later ones don't need a value *)
     Value.Attrs
       { attrs =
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
     let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc attrs in
     Value.Attrs
       { attrs =
           (* TODO: evaluate whether parallelism helps here *)
           Map.mapi attrs ~f:(fun ~key ~data ->
             Value.thunk (fun par ->
               Eval.apply par ~env ~loc f [: Value.String (Ident.name key); data :]))
       })
  ; Ident.of_string "nixPath", Search_path.to_value Search_path.from_environment
  ; (* The version of nix whose behaviour we implement *)
    Ident.of_string "nixVersion", String "2.34.9"
  ; (mk2 "partition"
     @@ strict2
     @@ fun par ~env ~loc #(pred, list) ->
     let list = Value.to_list_exn par ~loc list in
     let length = Iarray.length list in
     let arr = Parallel.Arrays.Iarray.of_iarray list in
     let trues = Capsule.Sync.With_mutex.create (fun () -> Vec.create ()) in
     let falses = Capsule.Sync.With_mutex.create (fun () -> Vec.create ()) in
     Parallel.for_ par ~start:0 ~stop:length ~f:(fun par i ->
       let elt = Parallel.Arrays.Iarray.get arr i in
       let res = Eval.apply par ~env ~loc pred [: elt :] |> Value.to_bool_exn par ~loc in
       let push_to = if res then trues else falses in
       Capsule.Sync.With_mutex.with_lock (Parallel.sync par) push_to ~f:(fun _sync v ->
         Vec.push_back v elt)
       [@nontail]);
     let extract v_mut =
       v_mut |> Capsule.Sync.With_mutex.destroy (Parallel.sync par) |> Vec.to_iarray
     in
     Value.Attrs
       { attrs =
           Ident.Map.of_alist_exn
             [ Ident.of_string "right", Value.List (extract trues)
             ; Ident.of_string "wrong", Value.List (extract falses)
             ]
       })
  ; (mk1 "pathExists"
     @@ fun par ~env ~loc arg ->
     let path = Eval.coerce_to_path par ~env ~loc arg in
     (* A string ending in [/] or [/.] has to be a directory *)
     let must_be_dir =
       match Value.recursive_force par arg with
       | String s -> String.is_suffix s ~suffix:"/" || String.is_suffix s ~suffix:"/."
       | _ -> false
     in
     (* Symlinks are followed only for a directory, so a broken symlink exists *)
     let path_string = File_path.Absolute.to_string path in
     match
       if must_be_dir then Core_unix.stat path_string else Core_unix.lstat path_string
     with
     | { st_kind = S_DIR; _ } -> Bool true
     | _ -> Bool (not must_be_dir)
     | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) -> Bool false
     | exception Core_unix.Unix_error (error, _, _) ->
       Diagnostic.raise
         ~loc
         [%string
           "getting status of %{Diagnostic.quote path_string}: %{Core_unix.Error.message \
            error}"])
  ; (mk3 "replaceStrings"
     @@ fun par ~env:_ ~loc #(from, to_, s) ->
     let #(from, to_, s) =
       Parallel.fork_join3
         par
         (fun par ->
           Value.to_list_exn par ~loc from
           |> Parallel.Arrays.Iarray.of_iarray
           |> Parallel.Arrays.Iarray.map par ~f:(fun par from -> string_exn par ~loc from)
           |> Parallel.Arrays.Iarray.to_iarray)
         (fun par -> Value.to_list_exn par ~loc to_)
         (fun par -> string_exn par ~loc s)
     in
     if Iarray.length from <> Iarray.length to_
     then
       Diagnostic.raise
         ~loc
         "'from' and 'to' arguments passed to builtins.replaceStrings have different \
          lengths";
     let length = String.length s in
     (* The index of the first string in [from] at [pos] *)
     let rec find_from ~pos i : int or_null =
       if i = Iarray.length from
       then Null
       else if String.is_substring_at s ~pos ~substring:(Iarray.get from i)
       then This i
       else find_from ~pos (i + 1)
     in
     let buf = Buffer.create length in
     (* Copies the character at [pos], if there is one, and returns the next position *)
     let copy_char pos =
       if pos < length then Buffer.add_char buf (String.get s pos);
       pos + 1
     in
     (* An empty string in [from] matches at every position, including the end *)
     let rec loop (par : Parallel.t @ local) pos =
       if pos <= length
       then (
         let next =
           match find_from ~pos 0 with
           | Null -> copy_char pos
           | This i ->
             (* Replacements are only forced if they're used *)
             Buffer.add_string buf (string_exn par ~loc (Iarray.get to_ i));
             let from = Iarray.get from i in
             if String.is_empty from then copy_char pos else pos + String.length from
         in
         loop par next)
     in
     loop par 0;
     Value.String (Buffer.contents buf))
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
         if Eval.apply par ~env ~loc less_than [: b.global; a.global :]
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
     match Regex.match_whole regex (string_exn par ~loc s) with
     | Null -> Value.Null
     | This groups -> Regex.groups_to_value groups)
  ; (mk2 "split"
     @@ fun par ~env:_ ~loc #(regex, s) ->
     let regex = Regex.of_value_exn par ~loc regex in
     Regex.split regex (string_exn par ~loc s)
     |> List.map ~f:(function
       | Regex.Split_part.Unmatched s -> Value.String s
       | Match groups -> Regex.groups_to_value groups)
     |> Iarray.of_list
     |> Value.List)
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
           Eval.coerce_to_string
             par
             ~env
             ~loc
             ~kind:Value.Coercion_kind.for_string_interpolation
             s)
     in
     if start >= String.length s
     then String ""
     else (
       (* A negative length means "to the end of the string" *)
       let rest = String.length s - start in
       let len = if len < 0 then rest else Int.min len rest in
       String (String.sub s ~pos:start ~len)))
  ; (mk1 "tail"
     @@ fun par ~env:_ ~loc list ->
     let list = Value.to_list_exn par ~loc list in
     if Iarray.is_empty list
     then Diagnostic.raise ~loc "'builtins.tail' called on an empty list"
     else List (Iarray.sub list ~pos:1 ~len:(Iarray.length list - 1)))
  ; (mk2 "trace"
     @@ fun par ~env:_ ~loc:_ #(message, v) ->
     let message =
       match Value.recursive_force par message with
       | String s -> s
       | message -> Value.describe message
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
       | exception Diagnostic.Error { catchable = true; _ } -> false, Value.Bool false
     in
     Value.Attrs
       { attrs =
           Ident.Map.of_alist_exn
             [ Ident.of_string "success", Value.Bool success
             ; Ident.of_string "value", value
             ]
       })
  ]
  @ toplevel_builtins
  |> Value.Attrs.of_alist_exn
  |> Value.Attrs
;;

(* [<foo>] desugars to [__findFile __nixPath "foo"], so these are in scope as well. TODO:
   Every builtin that isn't in [toplevel_builtins] should be in scope with a [__] prefix. *)
let underscore_builtins =
  match builtins with
  | Attrs { attrs } ->
    List.map [ "findFile"; "nixPath" ] ~f:(fun name ->
      Ident.of_string ("__" ^ name), Map.find_exn attrs (Ident.of_string name))
  | _ -> assert false
;;

let toplevel =
  Ident.Id_table.of_alist_exn
    ((Ident.of_string "builtins", builtins) :: (toplevel_builtins @ underscore_builtins))
;;

let add_to_env env = Env.with_toplevel env toplevel
