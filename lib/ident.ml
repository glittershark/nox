open! Core
include String

let quickcheck_generator = (String.gen' [@mode portable]) Char.gen_print

(* Identifiers that lex as keywords, and so must be quoted. [true], [false] and [null] are
   ordinary identifiers, bound in the initial environment.

   TODO: [or] can be an attribute name without quotes, as in [{ or = 1; }] and [x.or], but
   the parser doesn't allow that yet. *)
let keywords =
  String.Set.of_list
    [ "assert"; "else"; "if"; "in"; "inherit"; "let"; "or"; "rec"; "then"; "with" ]
;;

let to_string =
  let escape_string =
    String.Escaping.escape ~escapeworthy:[ '"'; '$'; '\\' ] ~escape_char:'\\'
    |> (Staged.unstage [@mode portable])
  in
  let is_valid_first_char chr =
    Char.is_alpha chr || [%equal: char] chr '_' || [%equal: char] chr '\''
  in
  fun s ->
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
