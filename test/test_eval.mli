open! Core

val test_parse_and_eval
  :  ?force:bool
  -> ?print:bool
  -> ?compare_against_nix:bool
  -> string
  -> unit

(** Evaluate an expression that's already parsed, and print the result. Errors don't show
    the source, so this works for expressions that can't be shown, like ones with invalid
    UTF-8. *)
val test_eval
  :  ?force:bool
  -> ?print:bool
  -> ?compare_against_nix:string
  -> ?loc:Nox.Location.t
  -> Nox.Ast.expr_desc
  -> unit
