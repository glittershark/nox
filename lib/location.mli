@@ portable

open! Core

(** A span of source code, from [start] (inclusive) to [end_] (exclusive) *)
type t =
  { file : File_path.Absolute.t or_null (** [Null] for source that isn't from a file *)
  ; start : Lexing.position
  ; end_ : Lexing.position
  }
[@@deriving sexp_of]

include Stringable.To_stringable with type t := t

(** The location of something that doesn't come from source code *)
val none : t

(** The [pos_fname] of the positions must be empty or come from
    [File_path.Absolute.to_string], as the parser sets it. *)
val of_positions : Lexing.position * Lexing.position -> t
