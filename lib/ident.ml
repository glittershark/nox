open! Core
include String

let quickcheck_generator = (String.gen' [@mode portable]) Char.gen_print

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
