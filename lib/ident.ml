open! Core

module T = struct
  type t =
    { id : int
    ; name : string
    }

  (* Interning makes equal names have equal ids, so only distinct identifiers need their
     names compared *)
  let compare a b = if a.id = b.id then 0 else String.compare a.name b.name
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
    let t = { id = Atomic.fetch_and_add next_id 1; name } in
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

module By_id = struct
  type nonrec t = t

  include%template Comparator.Make [@modality portable] (struct
      type nonrec t = t

      let compare a b = Int.compare a.id b.id
      let sexp_of_t = sexp_of_t
    end)
end
