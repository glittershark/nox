open! Core
open! Ox

module T = struct
  type t =
    { id : i64
    ; prefix : int (** See [prefix] *)
    ; name : string
    }

  (* Interning makes equal names have equal ids, so only distinct identifiers need their
     names compared, and most of those differ in their prefixes *)
  let compare a b =
    if I64.equal a.id b.id
    then 0
    else (
      let c = Int.compare a.prefix b.prefix in
      if c <> 0 then c else String.compare a.name b.name)
  ;;

  let sexp_of_t t = String.sexp_of_t t.name
end

include T

let table : (string, t) Portable_lockfree_htbl.t =
  Portable_lockfree_htbl.create ~shrinking_allowed:false (module String)
;;

let next_id = Atomic.make 0

(* The first 7 bytes of [name], padded with zeros, as a non-negative integer, so comparing
   two prefixes compares those bytes in [String.compare]'s order. Names with equal
   prefixes, including ["a"] and ["a\000"], still need comparing. *)
let prefix name =
  let len = Int.min (String.length name) 7 in
  let rec go i acc =
    if i = 7
    then acc
    else go (i + 1) ((acc lsl 8) lor if i < len then Char.to_int name.[i] else 0)
  in
  go 0 0
;;

let of_string name =
  match Portable_lockfree_htbl.find table name with
  | This t -> t
  | Null ->
    let t =
      { id = I64.of_int (Atomic.fetch_and_add next_id 1); prefix = prefix name; name }
    in
    (match Portable_lockfree_htbl.add table ~key:name ~data:t with
     | Null -> t
     | This t -> t)
;;

let name t = t.name

let quickcheck_generator =
  (Quickcheck.Generator.map [@mode portable])
    ((String.gen' [@mode portable]) Char.gen_print)
    ~f:of_string
;;

let quickcheck_observer =
  (Quickcheck.Observer.unmap [@mode portable]) String.quickcheck_observer ~f:name
;;

let quickcheck_shrinker =
  (Quickcheck.Shrinker.map [@mode portable])
    String.quickcheck_shrinker
    ~f:of_string
    ~f_inverse:name
;;

(* Identifiers that lex as keywords, and so must be quoted. [true], [false] and [null] are
   ordinary identifiers, bound in the initial environment. [or] is a keyword, but it can
   be an attribute name without quotes. *)
let keywords =
  String.Set.of_list
    [ "assert"; "else"; "if"; "in"; "inherit"; "let"; "rec"; "then"; "with" ]
;;

let string_literal s =
  let out = Buffer.create (String.length s + 2) in
  Buffer.add_char out '"';
  String.iteri s ~f:(fun i c ->
    match c with
    | '"' | '\\' ->
      Buffer.add_char out '\\';
      Buffer.add_char out c
    (* Only [${] would start an interpolation *)
    | '$' when i + 1 < String.length s && Char.equal s.[i + 1] '{' ->
      Buffer.add_string out "\\$"
    | '\n' -> Buffer.add_string out "\\n"
    | '\r' -> Buffer.add_string out "\\r"
    | '\t' -> Buffer.add_string out "\\t"
    | c -> Buffer.add_char out c);
  Buffer.add_char out '"';
  Buffer.contents out
;;

let to_string =
  let is_valid_first_char chr =
    Char.is_alpha chr || [%equal: char] chr '_' || [%equal: char] chr '\''
  in
  fun { name = s; id = _; prefix = _ } ->
    if String.is_empty s
       || Core.Set.mem keywords s
       || not
            (is_valid_first_char (String.nget s 0)
             && String.for_all s ~f:(fun char ->
               Char.is_alphanum char || List.mem ~equal:[%equal: char] [ '-'; '_' ] char)
            )
    then string_literal s
    else s
;;

include%template Comparable.Make_plain [@modality portable] (T)

let equal a b = I64.equal a.id b.id
let ( = ) = equal
let ( <> ) a b = not (equal a b)

module Id_table = struct
  type 'a t =
    { min_id : i64
    ; values : 'a or_null iarray
    }

  let empty = { min_id = #0L; values = [::] }

  let of_alist_exn alist =
    match List.map alist ~f:(fun (key, _) -> I64.to_int_exn key.id) with
    | [] -> { min_id = #0L; values = [::] }
    | first :: _ as ids ->
      let min_id, max_id =
        List.fold ids ~init:(first, first) ~f:(fun (lo, hi) id ->
          Int.min lo id, Int.max hi id)
      in
      (match List.find_a_dup alist ~compare:(fun (a, _) (b, _) -> compare a b) with
       | Some (key, _) ->
         raise_s [%message "Ident.Id_table.of_alist_exn: duplicate" (key : T.t)]
       | None -> ());
      (* Quadratic, but only ever used for small tables built at startup *)
      let values =
        Iarray.init
          (max_id - min_id + 1)
          ~f:(fun i ->
            List.find_map_or_null alist ~f:(fun (key, data) ->
              if Int.(I64.to_int_exn key.id = min_id + i) then This data else Null))
      in
      { min_id = I64.of_int min_id; values }
  ;;

  let[@inline] find t key =
    let i = I64.to_int_trunc I64.O.(key.id - t.min_id) in
    if Int.(i < 0 || i >= Iarray.length t.values)
    then Null
    else Iarray.unsafe_get t.values i
  ;;
end

module Predef = struct
  let all = of_string "all"
  let all_outputs = of_string "allOutputs"
  let args = of_string "args"
  let builder = of_string "builder"
  let column = of_string "column"
  let content_addressed = of_string "__contentAddressed"
  let dirty_rev = of_string "dirtyRev"
  let dirty_short_rev = of_string "dirtyShortRev"
  let drv_attrs = of_string "drvAttrs"
  let drv_path = of_string "drvPath"
  let file = of_string "file"
  let functor_ = of_string "__functor"
  let hash = of_string "hash"
  let hash_algo = of_string "hashAlgo"
  let ignore_nulls = of_string "__ignoreNulls"
  let impure = of_string "__impure"
  let json = of_string "__json"
  let key = of_string "key"
  let last_modified = of_string "lastModified"
  let last_modified_date = of_string "lastModifiedDate"
  let line = of_string "line"
  let name = of_string "name"
  let nar_hash = of_string "narHash"
  let operator = of_string "operator"
  let out_path = of_string "outPath"
  let output_hash = of_string "outputHash"
  let output_hash_algo = of_string "outputHashAlgo"
  let output_hash_mode = of_string "outputHashMode"
  let output_name = of_string "outputName"
  let outputs = of_string "outputs"
  let path = of_string "path"
  let prefix = of_string "prefix"
  let rev = of_string "rev"
  let rev_count = of_string "revCount"
  let right = of_string "right"
  let short_rev = of_string "shortRev"
  let start_set = of_string "startSet"
  let structured_attrs = of_string "__structuredAttrs"
  let submodules = of_string "submodules"
  let success = of_string "success"
  let system = of_string "system"
  let to_hash_format = of_string "toHashFormat"
  let to_string = of_string "__toString"
  let type_ = of_string "type"
  let value = of_string "value"
  let version = of_string "version"
  let wrong = of_string "wrong"
end
