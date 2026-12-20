open! Core
open! Import

module Method = struct
  type t =
    | Flat
    | Nar
  [@@deriving compare, equal, hash, sexp_of]

  (* Nix's [ContentAddressMethod::renderPrefix] *)
  let prefix = function
    | Flat -> ""
    | Nar -> "r:"
  ;;
end

module Output = struct
  type t =
    | Input_addressed of { path : Store_path.t }
    | Fixed of
        { path : Store_path.t
        ; method_ : Method.t
        ; hash : Nix_hash.t
        }
    | Deferred

  let path = function
    | Input_addressed { path } | Fixed { path; _ } -> Store_path.to_string path
    | Deferred -> ""
  ;;
end

type t =
  { name : string
  ; outputs : (string * Output.t) iarray
  ; input_drvs : (Store_path.t * string iarray) iarray
  ; input_srcs : Store_path.t iarray
  ; platform : string
  ; builder : string
  ; args : string iarray
  ; env : (string * string) iarray
  }

let compare_name (a, _) (b, _) = String.compare a b

(* [env] with a variable for each output, set to its path, replacing any of the same name.
   Both are sorted by name, without duplicates. *)
let add_output_env env outputs =
  let env_length = Iarray.length env in
  let outputs_length = Iarray.length outputs in
  let output_var i =
    let name, output = Iarray.unsafe_get outputs i in
    name, Output.path output
  in
  (* Merges the two, calling [f] with each variable and its index in the result. Returns
     the result's length. *)
  let merge ~(f @ local) =
    let mutable i = 0 in
    let mutable j = 0 in
    let mutable k = 0 in
    while i < env_length || j < outputs_length do
      let c =
        if i = env_length
        then 1
        else if j = outputs_length
        then -1
        else
          String.compare
            (fst (Iarray.unsafe_get env i))
            (fst (Iarray.unsafe_get outputs j))
      in
      if c < 0
      then (
        f k (Iarray.unsafe_get env i);
        i <- i + 1)
      else (
        f k (output_var j);
        if c = 0 then i <- i + 1;
        j <- j + 1);
      k <- k + 1
    done;
    k
  in
  if outputs_length = 0
  then env
  else (
    let result = Array.create ~len:(merge ~f:(fun _ _ -> ()) [@nontail]) (output_var 0) in
    ignore (merge ~f:(fun k var -> Array.unsafe_set result k var) : int);
    Iarray.unsafe_of_array__promise_no_mutation result)
;;

(* [(key, value)] pairs grouped by key, with the values of each sorted, without duplicates *)
let group_by_key (type key : immutable_data) (pairs : (key * string) iarray) ~compare =
  Iarray.dedup_and_sort pairs ~compare:(fun (a, x) (b, y) ->
    match compare a b with
    | 0 -> String.compare x y
    | c -> c)
  |> Iarray.group ~break:(fun (a, _) (b, _) -> compare a b <> 0)
  |> Iarray.map ~f:(fun group -> fst (Iarray.get group 0), Iarray.map group ~f:snd)
;;

let create ~name ~outputs ~input_drvs ~input_srcs ~platform ~builder ~args ~env =
  let outputs = Iarray.sort outputs ~compare:compare_name in
  { name
  ; outputs
  ; input_drvs = group_by_key (Iarray.of_list input_drvs) ~compare:Store_path.compare
  ; input_srcs =
      Iarray.dedup_and_sort (Iarray.of_list input_srcs) ~compare:Store_path.compare
  ; platform
  ; builder
  ; args
  ; env = add_output_env env outputs
  }
;;

let is_output t name = Iarray.exists t.outputs ~f:(fun (o, _) -> String.equal o name)

let with_input_addressed_paths t paths =
  let outputs =
    Iarray.map2_exn t.outputs paths ~f:(fun (name, _) path ->
      name, Output.Input_addressed { path })
  in
  let env =
    Iarray.map t.env ~f:(fun ((name, _) as var) ->
      match Iarray.findi_or_null outputs ~f:(fun _ (o, _) -> String.equal o name) with
      | This (i, _) -> name, Store_path.to_string (Iarray.get paths i)
      | Null -> var)
  in
  { t with outputs; env }
;;

let references t =
  Iarray.dedup_and_sort
    (Iarray.append t.input_srcs (Iarray.map t.input_drvs ~f:fst))
    ~compare:Store_path.compare
;;

(* [s] from [i] on, escaped, where the characters from [start] to [i] don't need escaping
   and haven't been added yet. Runs of characters that don't need escaping are added at
   once. *)
let rec add_escaped buf s ~start i =
  if i = String.length s
  then Buffer.add_substring buf s ~pos:start ~len:(i - start)
  else (
    let escaped =
      match String.unsafe_get s i with
      | '"' -> "\\\""
      | '\\' -> "\\\\"
      | '\n' -> "\\n"
      | '\r' -> "\\r"
      | '\t' -> "\\t"
      | _ -> ""
    in
    if String.is_empty escaped
    then add_escaped buf s ~start (i + 1)
    else (
      Buffer.add_substring buf s ~pos:start ~len:(i - start);
      Buffer.add_string buf escaped;
      add_escaped buf s ~start:(i + 1) (i + 1)))
;;

(* Nix's [printString]: quoted, with escapes *)
let add_string buf s =
  Buffer.add_char buf '"';
  add_escaped buf s ~start:0 0;
  Buffer.add_char buf '"'
;;

(* Nix's [printUnquotedString]: quoted, without escapes, for strings that are known not to
   need them, such as store paths *)
let add_unquoted buf s =
  Buffer.add_char buf '"';
  Buffer.add_string buf s;
  Buffer.add_char buf '"'
;;

let add_list buf items ~(f @ local) =
  Buffer.add_char buf '[';
  Iarray.iteri items ~f:(fun i item ->
    if i > 0 then Buffer.add_char buf ',';
    f item);
  Buffer.add_char buf ']'
;;

let add_pair buf (a, b) ~(f @ local) ~(g @ local) =
  Buffer.add_char buf '(';
  f buf a;
  Buffer.add_char buf ',';
  g buf b;
  Buffer.add_char buf ')'
;;

let add_method_algo buf method_ hash =
  Buffer.add_string buf (Method.prefix method_);
  Buffer.add_string buf (Nix_hash.Algorithm.to_string (Nix_hash.algorithm hash))
;;

(* Nix's [Derivation::unparse], with [input_drvs] given, so that they can be replaced with
   hashes *)
let unparse t ~mask_outputs ~input_drvs =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf "Derive([";
  Iarray.iteri t.outputs ~f:(fun i (name, (output : Output.t)) ->
    if i > 0 then Buffer.add_char buf ',';
    Buffer.add_char buf '(';
    add_unquoted buf name;
    Buffer.add_char buf ',';
    add_unquoted buf (if mask_outputs then "" else Output.path output);
    (match output with
     | Input_addressed _ | Deferred -> Buffer.add_string buf ",\"\",\"\""
     | Fixed { path = _; method_; hash } ->
       Buffer.add_string buf ",\"";
       add_method_algo buf method_ hash;
       Buffer.add_string buf "\",";
       add_unquoted buf (Nix_hash.to_string hash Base16));
    Buffer.add_char buf ')');
  Buffer.add_string buf "],";
  add_list
    buf
    input_drvs
    ~f:
      (add_pair buf ~f:add_unquoted ~g:(fun buf outputs ->
         add_list buf outputs ~f:(add_unquoted buf)));
  Buffer.add_char buf ',';
  add_list buf (t.input_srcs :> string iarray) ~f:(add_unquoted buf);
  Buffer.add_char buf ',';
  add_unquoted buf t.platform;
  Buffer.add_char buf ',';
  add_string buf t.builder;
  Buffer.add_char buf ',';
  add_list buf t.args ~f:(add_string buf);
  Buffer.add_char buf ',';
  add_list buf t.env ~f:(fun (name, value) ->
    let value = if mask_outputs && is_output t name then "" else value in
    add_pair buf (name, value) ~f:add_string ~g:add_string);
  Buffer.add_char buf ')';
  Buffer.contents buf
;;

let to_aterm t =
  unparse
    t
    ~mask_outputs:false
    ~input_drvs:(t.input_drvs :> (string * string iarray) iarray)
;;

let sha256 s = Nix_hash.globalize (Nix_hash.digest_string Sha256 s) [@nontail]

let output_path_name ~drv_name ~output =
  if String.equal output "out" then drv_name else drv_name ^ "-" ^ output
;;

let input_addressed_path ~loc ~drv_name ~output hash =
  Store_path.make
    ~loc
    ~type_:("output:" ^ output)
    ~hash
    ~name:(output_path_name ~drv_name ~output)
;;

let fixed_output_path ~loc ~name (method_ : Method.t) hash =
  match method_, Nix_hash.algorithm hash with
  | Nar, Sha256 -> Store_path.make ~loc ~type_:"source" ~hash ~name
  | _ ->
    Store_path.make
      ~loc
      ~type_:"output:out"
      ~hash:
        (sha256
           [%string
             "fixed:out:%{Method.prefix method_}%{Nix_hash.to_string \
              ~include_algorithm:true hash Base16}:"])
      ~name
;;

let is_fixed : Output.t -> bool = function
  | Fixed _ -> true
  | Input_addressed _ | Deferred -> false
;;

let hash_modulo t ~loc ~mask_outputs ~input_hashes =
  if (not (Iarray.is_empty t.outputs))
     && Iarray.for_all t.outputs ~f:(fun (_, output) -> is_fixed output)
  then
    Iarray.map t.outputs ~f:(fun (name, (output : Output.t)) ->
      match output with
      | Fixed { path; method_; hash } ->
        ( name
        , sha256
            [%string
              "fixed:out:%{Method.prefix method_}%{Nix_hash.Algorithm.to_string \
               (Nix_hash.algorithm hash)}:%{Nix_hash.to_string hash \
               Base16}:%{path#Store_path}"] )
      | Input_addressed _ | Deferred -> assert false)
  else (
    (* Each input derivation is replaced by the base 16 hash of the outputs used *)
    let input_drvs =
      Iarray.concat_map t.input_drvs ~f:(fun (drv_path, outputs) ->
        let hashes = input_hashes drv_path in
        Iarray.map outputs ~f:(fun output ->
          match
            Iarray.find_map_or_null hashes ~f:(fun (o, hash) ->
              if String.equal o output then This hash else Null)
          with
          | This hash -> hash, output
          | Null ->
            Diagnostic.raise
              ~loc
              [%string "no hash for output '%{output}' of derivation '%{t.name}'"]))
      |> group_by_key ~compare:String.compare
    in
    let hash = sha256 (unparse t ~mask_outputs ~input_drvs) in
    Iarray.map t.outputs ~f:(fun (name, _) -> name, hash))
;;
