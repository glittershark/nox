open! Core
open! Ox
open! Import

let experimental_feature_disabled ~loc feature =
  Diagnostic.raise
    ~loc
    [%string
      "experimental Nix feature '%{feature}' is disabled; add \
       '--extra-experimental-features %{feature}' to enable it"]
;;

let parse_method ~loc : string -> Derivation.Method.t = function
  | "recursive" | "nar" -> Nar
  | "flat" -> Flat
  | "text" -> experimental_feature_disabled ~loc "dynamic-derivations"
  | "git" -> experimental_feature_disabled ~loc "git-hashing"
  | s ->
    Diagnostic.raise ~loc [%string "invalid value '%{s}' for 'outputHashMode' attribute"]
;;

(* Nix's [newHashAllowEmpty] *)
let parse_output_hash ~loc s ~(algorithm : Nix_hash.Algorithm.t or_null) =
  match String.is_empty s, algorithm with
  | false, _ -> Nix_hash.globalize (Nix_hash.parse_exn ~loc s ~algorithm) [@nontail]
  | true, Null -> Diagnostic.raise ~loc "empty hash requires explicit hash algorithm"
  | true, This algorithm ->
    let hash = Nix_hash.zero algorithm in
    Out_channel.output_string
      stderr
      [%string "warning: found empty hash, assuming '%{Nix_hash.to_string hash Sri}'\n"];
    Out_channel.flush stderr;
    hash
;;

(* Nix's [handleOutputs] *)
let check_outputs ~loc outputs =
  Iarray.iteri outputs ~f:(fun i output ->
    if Iarray.existsi outputs ~f:(fun j o -> j < i && String.equal o output)
    then Diagnostic.raise ~loc [%string "duplicate derivation output '%{output}'"];
    if String.equal output "drvPath"
    then Diagnostic.raise ~loc "invalid derivation output name 'drvPath'");
  if Iarray.is_empty outputs
  then Diagnostic.raise ~loc "derivation cannot have an empty set of outputs";
  outputs
;;

(* Coerced as Nix's [coerceToString] with [coerceMore] and [copyToStore] *)
let coerce par ~env ~loc v =
  Eval.coerce_to_string_with_context
    par
    ~env
    ~loc
    ~kind:{ strong = true; import_paths = true }
    v [@nontail]
;;

(* [ident]'s value in [attrs], unless it's null and [ignore_nulls] is set *)
let find_attr par ~ignore_nulls attrs ident =
  match Map.find_or_null attrs ident with
  | This v when ignore_nulls && Value.is_null par v -> Null
  | found -> found
;;

(* The attributes that are passed to the builder, each converted by [f], in parallel.
   Returns them in reverse order of name, with all of their contexts. *)
let passed_attrs
  (type a : value mod contended portable)
  par
  ~loc
  ~ignore_nulls
  ~structured_attrs
  attrs
  ~f
  =
  let converted =
    Parallel.Map.filter_map par attrs ~f:(fun par ~key ~data:v ->
      if (ignore_nulls && Value.is_null par v)
         || Ident.equal key Ident.Predef.ignore_nulls
         || Ident.equal key Ident.Predef.args
         || (structured_attrs && Ident.equal key Ident.Predef.structured_attrs)
      then None (* These two are never passed to the builder, even if they're false *)
      else if Ident.equal key Ident.Predef.content_addressed
      then (
        if Value.to_bool_exn par ~loc v
        then experimental_feature_disabled ~loc "ca-derivations";
        None)
      else if Ident.equal key Ident.Predef.impure
      then (
        if Value.to_bool_exn par ~loc v
        then experimental_feature_disabled ~loc "impure-derivations";
        None)
      else (
        let #(x, c) = f par key v in
        let converted : a * String_context.t or_null = x, c in
        Some converted))
  in
  let passed = stack_ (ref []) in
  let context = stack_ (ref Null) in
  Map.iteri converted ~f:(fun ~key ~data:(x, c) ->
    passed := (Ident.name key, x) :: !passed;
    context := String_context.union_or_null !context c);
  #(!passed, !context)
;;

(* The builder's arguments, coerced in parallel, with their context *)
let coerce_args par ~env ~loc
  : Value.t or_null -> string iarray * String_context.t or_null
  = function
  | Null -> [::], Null
  | This args ->
    let coerced =
      Value.to_list_exn par ~loc args
      |> Parallel.Arrays.Iarray.of_iarray
      |> Parallel.Arrays.Iarray.map par ~f:(fun par v ->
        let #(s, c) = coerce par ~env ~loc v in
        let coerced : string * String_context.t or_null = s, c in
        coerced)
      |> Parallel.Arrays.Iarray.to_iarray
    in
    let context = stack_ (ref Null) in
    Iarray.iter coerced ~f:(fun (_, c) ->
      context := String_context.union_or_null !context c);
    Iarray.map coerced ~f:(fun (s, _) -> s), !context
;;

(* What the attributes other than [args] say about the derivation *)
type described =
  { env : (string * string) iarray (** Sorted by name *)
  ; context : String_context.t or_null
  ; builder : string or_null
  ; system : string or_null
  ; output_hash : string or_null
  ; output_hash_algo : string or_null
  ; output_hash_mode : string or_null
  ; outputs : string iarray
  }

(* The value of the variable [name] in [env], which is sorted by name *)
let find_var env name =
  let rec search lo hi =
    if lo >= hi
    then Null
    else (
      let mid = (lo + hi) / 2 in
      let var_name, value = Iarray.unsafe_get env mid in
      let c = String.compare var_name name in
      if c = 0 then This value else if c < 0 then search (mid + 1) hi else search lo mid)
  in
  search 0 (Iarray.length env)
;;

(* Without [__structuredAttrs], each attribute is an environment variable *)
let describe_env par ~env ~loc ~ignore_nulls attrs =
  let #(vars, context) =
    passed_attrs par ~loc ~ignore_nulls ~structured_attrs:false attrs ~f:(fun par key v ->
      if Ident.equal key Ident.Predef.json
      then
        Diagnostic.raise
          ~loc
          "setting structured attributes with '__json' isn't supported; set \
           '__structuredAttrs = true' instead";
      coerce par ~env ~loc v)
  in
  let env = Iarray.of_list_rev vars in
  let var ident = find_var env (Ident.name ident) in
  { env
  ; context
  ; builder = var Ident.Predef.builder
  ; system = var Ident.Predef.system
  ; output_hash = var Ident.Predef.output_hash
  ; output_hash_algo = var Ident.Predef.output_hash_algo
  ; output_hash_mode = var Ident.Predef.output_hash_mode
  ; outputs =
      (match var Ident.Predef.outputs with
       | Null -> [: "out" :]
       | This s ->
         String.split_on_chars s ~on:[ ' '; '\t'; '\n'; '\r' ]
         |> List.filter ~f:(fun s -> not (String.is_empty s))
         |> Iarray.of_list
         |> check_outputs ~loc)
  }
;;

(* With [__structuredAttrs], the attributes are in [__json] *)
let describe_structured par ~env ~loc ~ignore_nulls attrs =
  let #(json, context) =
    passed_attrs par ~loc ~ignore_nulls ~structured_attrs:true attrs ~f:(fun par _ v ->
      To_json.to_jsonaf par ~env ~loc v)
  in
  let find ident = find_attr par ~ignore_nulls attrs ident in
  let string ident =
    match find ident with
    | Null -> Null
    | This v -> This (Value.string_without_context_exn par ~loc v)
  in
  { env = [: "__json", To_json.to_string (`Object (List.rev json)) :]
  ; context
  ; builder =
      (match find Ident.Predef.builder with
       | Null -> Null
       | This v -> This (Value.string_exn par ~loc v))
  ; system = string Ident.Predef.system
  ; output_hash = string Ident.Predef.output_hash
  ; output_hash_algo = string Ident.Predef.output_hash_algo
  ; output_hash_mode = string Ident.Predef.output_hash_mode
  ; outputs =
      (match find Ident.Predef.outputs with
       | Null -> [: "out" :]
       | This v ->
         Iarray.map
           (Value.to_list_exn par ~loc v)
           ~f:(Value.string_without_context_exn par ~loc)
         |> check_outputs ~loc)
  }
;;

let required ~loc name : string or_null -> string = function
  | This s when not (String.is_empty s) -> s
  | This _ | Null ->
    Diagnostic.raise ~loc [%string "required attribute '%{name}' missing"]
;;

(* Everything that the attributes' strings refer to: [#(input_drvs, input_srcs)] *)
let inputs store ~loc context =
  match context with
  | Null -> #([], [])
  | This context ->
    let drvs = stack_ (ref []) in
    let srcs = stack_ (ref []) in
    Iarray.iter
      (String_context.by_path context)
      ~f:(fun { path; opaque; drv_deep; outputs } ->
        if opaque then srcs := path :: !srcs;
        Iarray.iter outputs ~f:(fun output -> drvs := (path, output) :: !drvs);
        if drv_deep
        then
          (* The derivation and everything it refers to, with all of the outputs of each
             derivation *)
          List.iter (Store.closure store ~loc path) ~f:(fun path ->
            srcs := path :: !srcs;
            if Store_path.is_derivation path
            then
              Iarray.iter (Store.derivation_hashes store ~loc path) ~f:(fun (output, _) ->
                drvs := (path, output) :: !drvs)
              [@nontail])
          [@nontail]);
    #(!drvs, !srcs)
;;

let check_output_path ~loc ~drv_name ~output hash =
  let path = Derivation.input_addressed_path ~drv_name ~output hash in
  match Store_path.Name.error (Derivation.output_path_name ~drv_name ~output) with
  | Null -> path
  | This error ->
    Diagnostic.raise
      ~loc
      [%string "path '%{Store_path.base_name path}' is not a valid store path: %{error}"]
;;

(* Nix's [prim_derivationStrict] *)
let derivation_strict par ~env ~loc arg =
  let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc arg in
  let drv_name =
    match Map.find_or_null attrs Ident.Predef.name with
    | Null -> Diagnostic.raise ~loc "attribute 'name' missing"
    | This name -> Value.string_without_context_exn par ~loc name
  in
  (match Store_path.Name.error drv_name with
   | Null -> ()
   | This error ->
     Diagnostic.raise
       ~loc
       [%string "invalid derivation name: %{error}. Please pass a different 'name'."]);
  let bool_attr ident =
    match Map.find_or_null attrs ident with
    | Null -> false
    | This v -> Value.to_bool_exn par ~loc v
  in
  let ignore_nulls = bool_attr Ident.Predef.ignore_nulls in
  let structured_attrs = bool_attr Ident.Predef.structured_attrs in
  let #((args, args_context), described) =
    Parallel.fork_join2
      par
      (fun par ->
        (* The builder's arguments, rather than an environment variable *)
        coerce_args par ~env ~loc (find_attr par ~ignore_nulls attrs Ident.Predef.args))
      (fun par ->
        if structured_attrs
        then describe_structured par ~env ~loc ~ignore_nulls attrs
        else describe_env par ~env ~loc ~ignore_nulls attrs)
  in
  (* Nix's [parseHashAlgoOpt]: an unknown algorithm is the same as none *)
  let output_hash_algo =
    match described.output_hash_algo with
    | Null -> Null
    | This s -> Nix_hash.Algorithm.of_string s
  in
  let method_ : Derivation.Method.t =
    match described.output_hash_mode with
    | Null -> Flat
    | This s -> parse_method ~loc s
  in
  let builder = required ~loc "builder" described.builder in
  let platform = required ~loc "system" described.system in
  if Store_path.is_derivation drv_name
  then
    Diagnostic.raise
      ~loc
      "derivation names are allowed to end in '.drv' only if they produce a single \
       derivation file";
  let store = Env.store env in
  let #(input_drvs, input_srcs) =
    inputs store ~loc (String_context.union_or_null args_context described.context)
  in
  let create outputs =
    Derivation.create
      ~name:drv_name
      ~outputs
      ~input_drvs
      ~input_srcs
      ~platform
      ~builder
      ~args
      ~env:described.env
  in
  let drv =
    match described.output_hash with
    | This output_hash ->
      (match described.outputs with
       | [: "out" :] -> ()
       | _ ->
         Diagnostic.raise
           ~loc
           "multiple outputs are not supported in fixed-output derivations");
      let hash = parse_output_hash ~loc output_hash ~algorithm:output_hash_algo in
      let path = Derivation.fixed_output_path ~name:drv_name method_ hash in
      create [: "out", Derivation.Output.Fixed { path; method_; hash } :]
    | Null ->
      (* The output paths are computed from the derivation without them *)
      let drv =
        create
          (Iarray.map described.outputs ~f:(fun output ->
             output, Derivation.Output.Deferred))
      in
      Derivation.hash_modulo drv ~loc ~mask_outputs:true ~input_hashes:(fun drv_path ->
        Store.derivation_hashes store ~loc drv_path)
      |> Iarray.map ~f:(fun (output, hash) ->
        check_output_path ~loc ~drv_name ~output hash)
      |> Derivation.with_input_addressed_paths drv
  in
  let drv_path = Store.add_derivation store ~loc drv in
  Value.Attrs
    (Value.Attrs.of_alist_exn
       (( Ident.Predef.drv_path
        , Value.create_string_with_context
            drv_path
            (String_context.of_list [ Drv_deep { drv_path } ]) )
        :: Iarray.fold_right drv.outputs ~init:[] ~f:(fun (output, o) acc ->
          ( Ident.of_string output
          , Value.create_string_with_context
              (Derivation.Output.path o)
              (String_context.of_list [ Built { drv_path; output } ]) )
          :: acc)))
;;

let derivation par ~env ~loc arg =
  let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc arg in
  let output_names =
    match Map.find_or_null attrs Ident.Predef.outputs with
    | This outputs ->
      Value.to_list_exn par ~loc outputs
      |> Parallel.Arrays.Iarray.of_iarray
      |> Parallel.Arrays.Iarray.map par ~f:(fun par output ->
        Value.string_without_context_exn par ~loc output)
      |> Parallel.Arrays.Iarray.to_iarray
    | Null -> [: "out" :]
  in
  if Iarray.is_empty output_names
  then Diagnostic.raise ~loc "'builtins.head' called on an empty list";
  let strict = Value.thunk (fun par -> derivation_strict par ~env ~loc arg) in
  let strict_attr ident =
    Value.thunk (fun par ->
      Value.Attrs.find_exn (Value.to_attrs_exn par ~loc strict) ~loc ident)
  in
  let drv_path = strict_attr Ident.Predef.drv_path in
  (* Each output's attrset is the common attrset, which includes every output's attrset *)
  let common = Set_once.Atomic.create () in
  let output_idents = Iarray.map output_names ~f:Ident.of_string in
  let output_values =
    Iarray.mapi output_idents ~f:(fun i ident ->
      let out_path = strict_attr ident in
      let output_name = Value.String (Iarray.get output_names i) in
      Value.thunk (fun _ ->
        match Set_once.Atomic.get_exn common with
        | Value.Attrs { attrs } ->
          Value.Attrs
            { attrs =
                attrs
                |> Map.set ~key:Ident.Predef.out_path ~data:out_path
                |> Map.set ~key:Ident.Predef.drv_path ~data:drv_path
                |> Map.set ~key:Ident.Predef.type_ ~data:(Value.String "derivation")
                |> Map.set ~key:Ident.Predef.output_name ~data:output_name
            }
        | _ -> assert false))
  in
  (* The first output of each name, as [listToAttrs] gives *)
  let mutable attrs = attrs in
  for i = Iarray.length output_idents - 1 downto 0 do
    attrs
    <- Map.set attrs ~key:(Iarray.get output_idents i) ~data:(Iarray.get output_values i)
  done;
  Set_once.Atomic.set_exn
    common
    (Value.Attrs
       { attrs =
           attrs
           |> Map.set ~key:Ident.Predef.all ~data:(Value.List output_values)
           |> Map.set ~key:Ident.Predef.drv_attrs ~data:arg
       });
  Value.recursive_force par (Iarray.get output_values 0)
;;
