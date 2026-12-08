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

(** From the start of [t1] to the end of [t2], which must be in the same file *)
val span : t -> t -> t

(** Whether [t] doesn't point to any source code, like [none] *)
val is_none : t -> bool

(** The line and column (both 1-based, the column in bytes) where [t] starts *)
val start_line_and_column : t -> int * int

(** The [pos_fname] of the positions must be empty or come from
    [File_path.Absolute.to_string], as the parser sets it. *)
val of_positions : Lexing.position * Lexing.position -> t
