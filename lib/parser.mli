@@ portable

open! Core

(** Parsing is thread-safe: any number of parses can run at once. *)

(** [file], if given, is where the source came from, for locations and errors.

    Raises [Diagnostic.Error] if the input can't be lexed or parsed, located at the token
    where that happened. *)
val parse_string : ?file:File_path.Absolute.t -> string -> Ast.expr

(** Parse the contents of the file at the given path *)
val parse_file : File_path.Absolute.t -> Ast.expr

module Attr_path : sig
  val parse_string : string -> Ast.attr_path
  val arg_type : Ast.attr_path Command.Arg_type.t
end
