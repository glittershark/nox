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

(* Where a derivation's ATerm is written. Mostly it's only hashed, and then it goes to the
   hash through a buffer on the stack, so that the text is never on the heap. *)
module Sink = struct
  type target =
    | Hash of Nix_hash.Incremental.t
    | Text of Buffer.t

  type t =
    { chunk : bytes (** What hasn't been hashed yet. Not used for [Text]. *)
    ; mutable len : int (** How much of [chunk] is used *)
    ; target : target @@ global
    }

  let chunk_size = 4096

  let flush (t @ local) =
    match t.target with
    | Text (_ : Buffer.t) -> ()
    | Hash hash ->
      if t.len > 0
      then (
        Nix_hash.Incremental.add_substring
          hash
          (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:t.chunk)
          ~pos:0
          ~len:t.len;
        t.len <- 0)
  ;;

  let add_char (t @ local) c =
    match t.target with
    | Text buffer -> Buffer.add_char buffer c
    | Hash (_ : Nix_hash.Incremental.t) ->
      if t.len = chunk_size then flush t;
      Bytes.unsafe_set t.chunk t.len c;
      t.len <- t.len + 1
  ;;

  let add_substring (t @ local) s ~pos ~len =
    match t.target with
    | Text buffer -> Buffer.add_substring buffer s ~pos ~len
    | Hash hash ->
      if len > chunk_size - t.len then flush t;
      if len >= chunk_size
      then Nix_hash.Incremental.add_substring hash s ~pos ~len
      else (
        Bytes.From_string.blit ~src:s ~src_pos:pos ~dst:t.chunk ~dst_pos:t.len ~len;
        t.len <- t.len + len)
  ;;

  let add_string (t @ local) s = add_substring t s ~pos:0 ~len:(String.length s)
end

(* [s] from [i] on, escaped, where the characters from [start] to [i] don't need escaping
   and haven't been added yet. Runs of characters that don't need escaping are added at
   once. *)
let rec add_escaped (sink @ local) s ~start i =
  if i = String.length s
  then Sink.add_substring sink s ~pos:start ~len:(i - start)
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
    then add_escaped sink s ~start (i + 1)
    else (
      Sink.add_substring sink s ~pos:start ~len:(i - start);
      Sink.add_string sink escaped;
      add_escaped sink s ~start:(i + 1) (i + 1)))
;;

(* Nix's [printString]: quoted, with escapes *)
let add_string (sink @ local) s =
  Sink.add_char sink '"';
  add_escaped sink s ~start:0 0;
  Sink.add_char sink '"'
;;

(* Nix's [printUnquotedString]: quoted, without escapes, for strings that are known not to
   need them, such as store paths *)
let add_unquoted (sink @ local) s =
  Sink.add_char sink '"';
  Sink.add_string sink s;
  Sink.add_char sink '"'
;;

let add_list (sink @ local) items ~(f @ local) =
  Sink.add_char sink '[';
  Iarray.iteri items ~f:(fun i item ->
    if i > 0 then Sink.add_char sink ',';
    f item);
  Sink.add_char sink ']'
;;

let add_method_algo (sink @ local) method_ hash =
  Sink.add_string sink (Method.prefix method_);
  Sink.add_string sink (Nix_hash.Algorithm.to_string (Nix_hash.algorithm hash))
;;

(* Nix's [Derivation::unparse], with [input_drvs] given, so that they can be replaced with
   hashes *)
let unparse (sink @ local) t ~mask_outputs ~input_drvs =
  Sink.add_string sink "Derive([";
  Iarray.iteri t.outputs ~f:(fun i (name, (output : Output.t)) ->
    if i > 0 then Sink.add_char sink ',';
    Sink.add_char sink '(';
    add_unquoted sink name;
    Sink.add_char sink ',';
    add_unquoted sink (if mask_outputs then "" else Output.path output);
    (match output with
     | Input_addressed _ | Deferred -> Sink.add_string sink ",\"\",\"\""
     | Fixed { path = _; method_; hash } ->
       Sink.add_string sink ",\"";
       add_method_algo sink method_ hash;
       Sink.add_string sink "\",";
       add_unquoted sink (Nix_hash.to_string hash Base16));
    Sink.add_char sink ')');
  Sink.add_string sink "],";
  add_list sink input_drvs ~f:(fun (drv, outputs) ->
    Sink.add_char sink '(';
    add_unquoted sink drv;
    Sink.add_char sink ',';
    add_list sink outputs ~f:(fun output -> add_unquoted sink output);
    Sink.add_char sink ')');
  Sink.add_char sink ',';
  add_list sink (t.input_srcs :> string iarray) ~f:(fun src -> add_unquoted sink src);
  Sink.add_char sink ',';
  add_unquoted sink t.platform;
  Sink.add_char sink ',';
  add_string sink t.builder;
  Sink.add_char sink ',';
  add_list sink t.args ~f:(fun arg -> add_string sink arg);
  Sink.add_char sink ',';
  add_list sink t.env ~f:(fun (name, value) ->
    Sink.add_char sink '(';
    add_string sink name;
    Sink.add_char sink ',';
    add_string sink (if mask_outputs && is_output t name then "" else value);
    Sink.add_char sink ')');
  Sink.add_char sink ')'
;;

(* The SHA-256 of the ATerm that [unparse] writes *)
let unparse_hash t ~mask_outputs ~input_drvs =
  let hash = Nix_hash.Incremental.create Sha256 in
  let sink =
    stack_
      { Sink.chunk = (Bytes.create [@alloc stack]) Sink.chunk_size
      ; len = 0
      ; target = Hash hash
      }
  in
  unparse sink t ~mask_outputs ~input_drvs;
  Sink.flush sink;
  Nix_hash.Incremental.finish hash
;;

let to_aterm t =
  let buffer = Buffer.create 1024 in
  let sink = stack_ { Sink.chunk = Bytes.create 0; len = 0; target = Text buffer } in
  unparse
    sink
    t
    ~mask_outputs:false
    ~input_drvs:(t.input_drvs :> (string * string iarray) iarray);
  Buffer.contents buffer
;;

let aterm_hash t =
  unparse_hash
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
    let hash = unparse_hash t ~mask_outputs ~input_drvs in
    Iarray.map t.outputs ~f:(fun (name, _) -> name, hash))
;;
