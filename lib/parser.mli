@@ portable

open! Core

(** Parsing is thread-safe: any number of parses can run at once. *)

(** Raised if the input can't be lexed or parsed. The message describes the error and
    where it is in the input, and is what's printed for the exception. *)
exception Error of string

(** [file], if given, is where the source came from, for locations and errors *)
val parse_string : ?file:File_path.Absolute.t -> string -> Ast.expr

(** Parse the contents of the file at the given path *)
val parse_file : File_path.Absolute.t -> Ast.expr
