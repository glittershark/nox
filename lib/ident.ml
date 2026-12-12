open! Core
open! Ox

module T = struct
  type t =
    { id : i64
    ; name : string
    }

  (* Interning makes equal names have equal ids, so only distinct identifiers need their
     names compared *)
  let compare a b = if I64.equal a.id b.id then 0 else String.compare a.name b.name
  let sexp_of_t t = String.sexp_of_t t.name
end

include T

let table : (string, t) Portable_lockfree_htbl.t =
  Portable_lockfree_htbl.create ~shrinking_allowed:false (module String)
;;

let next_id = Atomic.make 0

let of_string name =
  match Portable_lockfree_htbl.find table name with
  | This t -> t
  | Null ->
    let t = { id = I64.of_int (Atomic.fetch_and_add next_id 1); name } in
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

let to_string =
  let escape_string =
    String.Escaping.escape ~escapeworthy:[ '"'; '$'; '\\' ] ~escape_char:'\\'
    |> (Staged.unstage [@mode portable])
  in
  let is_valid_first_char chr =
    Char.is_alpha chr || [%equal: char] chr '_' || [%equal: char] chr '\''
  in
  fun { name = s; id = _ } ->
    if String.is_empty s
       || Core.Set.mem keywords s
       || not
            (is_valid_first_char (String.nget s 0)
             && String.for_all s ~f:(fun char ->
               Char.is_alphanum char || List.mem ~equal:[%equal: char] [ '-'; '_' ] char)
            )
    then "\"" ^ escape_string s ^ "\""
    else s
;;

include%template Comparable.Make_plain [@modality portable] (T)

(* A little-endian Patricia tree on ids (Okasaki and Gill, "Fast Mergeable Integer Maps").
   Branching on the lowest bit where keys differ keeps it balanced, as ids are allocated
   sequentially. Keys are unboxed, so the bit operations don't need to untag and retag. *)
module Id_map = struct
  open I64.O

  type 'a t =
    | Empty
    | Leaf of i64 * 'a
    (* [Branch (prefix, bit, zero, one)]: every key in [zero] and [one] has the bits below
       [bit] equal to [prefix], and [bit] clear in [zero] and set in [one] *)
    | Branch of i64 * i64 * 'a t * 'a t

  let empty = Empty
  let is_clear key ~bit = key land bit = #0L
  let prefix key ~bit = key land (bit - #1L)

  let join key0 t0 key1 t1 =
    let bit =
      let diff = key0 lxor key1 in
      diff land I64.neg diff
    in
    if is_clear key0 ~bit
    then Branch (prefix key0 ~bit, bit, t0, t1)
    else Branch (prefix key0 ~bit, bit, t1, t0)
  ;;

  let rec set_id t ~key ~data =
    match t with
    | Empty -> Leaf (key, data)
    | Leaf (key', _) ->
      if key = key' then Leaf (key, data) else join key (Leaf (key, data)) key' t
    | Branch (prefix', bit, zero, one) ->
      if prefix key ~bit <> prefix'
      then join key (Leaf (key, data)) prefix' t
      else if is_clear key ~bit
      then Branch (prefix', bit, set_id zero ~key ~data, one)
      else Branch (prefix', bit, zero, set_id one ~key ~data)
  ;;

  let[@inline] set t ~key ~data = set_id t ~key:key.id ~data

  (* Only the leaf's key needs checking: if the key isn't in [t], whichever leaf the key's
     bits lead to has a different key *)
  let rec find_id t key =
    match t with
    | Empty -> Null
    | Leaf (key', data) -> if key = key' then This data else Null
    | Branch (_, bit, zero, one) -> find_id (if is_clear key ~bit then zero else one) key
  ;;

  let[@inline] find t key = find_id t key.id
end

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
  let all_outputs = of_string "allOutputs"
  let functor_ = of_string "__functor"
  let hash = of_string "hash"
  let hash_algo = of_string "hashAlgo"
  let key = of_string "key"
  let operator = of_string "operator"
  let out_path = of_string "outPath"
  let outputs = of_string "outputs"
  let path = of_string "path"
  let prefix = of_string "prefix"
  let right = of_string "right"
  let start_set = of_string "startSet"
  let success = of_string "success"
  let to_hash_format = of_string "toHashFormat"
  let to_string = of_string "__toString"
  let value = of_string "value"
  let wrong = of_string "wrong"
end
