open! Core

val test_parse_and_eval
  :  ?force:bool
  -> ?print:bool
  -> ?compare_against_nix:bool
  -> string
  -> unit
