@@ portable

open! Core

(** Source code that was parsed, which locations point into *)
module Source : sig
  type t : value mod contended portable

  (** The source [contents], from [file], or not from a file if it's [Null] *)
  val create : file:File_path.Absolute.t or_null -> string -> t

  val file : t -> File_path.Absolute.t or_null
end

(** A span of source code, as byte offsets from [start] (inclusive) to [end_] (exclusive).
    Lines and columns are worked out from the source when they're needed. *)
type t =
  { source : Source.t
  ; start : int
  ; end_ : int
  }
[@@deriving sexp_of]

include Stringable.To_stringable with type t := t

(** The location of something that doesn't come from source code *)
val none : t

(** The file [t] is in, or [Null] for source that isn't from a file *)
val file : t -> File_path.Absolute.t or_null

(** From the start of [t1] to the end of [t2], which must be in the same source *)
val span : t -> t -> t

(** Whether [t] doesn't point to any source code, like [none] *)
val is_none : t -> bool

(** The line and column (both 1-based, the column in bytes) where [t] starts *)
val start_line_and_column : t -> int * int
