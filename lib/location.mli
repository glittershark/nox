@@ portable

open! Core

(** Source code that was parsed, which locations point into *)
module Source : sig
  type t : value mod contended portable

  (** The source [contents], from [file], or not from a file if it's [Null]. It's kept for
      as long as the program runs, since any location could be in it. Raises if there's
      more than 16 GiB of source code in total. *)
  val create : file:File_path.Absolute.t or_null -> string -> t

  val file : t -> File_path.Absolute.t or_null

  (** The global position of the source's first byte. Every source has its own range of
      global positions, so one is enough to say which source it's in. *)
  val first_position : t -> int
end

(** A span of source code. It's an immediate, so it's free to store and pass around. Which
    source it's in, and its lines and columns, are worked out when they're needed.

    Spans longer than 256 MiB are cut short. *)
type t : immediate [@@deriving sexp_of]

include Stringable.To_stringable with type t := t

(** From byte offset [start] (inclusive) to [end_] (exclusive) of the source *)
val create : Source.t -> start:int -> end_:int -> t

(** Like [create], but with global positions, which must be in the same source *)
val of_positions : start:int -> end_:int -> t

(** The byte offsets of [t] in its source, as for [create], or [-1] for [none] *)
val start_and_end : t -> #(int * int)

(** The location of something that doesn't come from source code *)
val none : t

(** The file [t] is in, or [Null] for source that isn't from a file *)
val file : t -> File_path.Absolute.t or_null

(** From the start of [t1] to the end of [t2], which must be in the same source, or [none]
    if either is *)
val span : t -> t -> t

(** Whether [t1] and [t2] start at the same place in the same source *)
val same_start : t -> t -> bool

(** Whether [t] doesn't point to any source code, like [none] *)
val is_none : t -> bool

(** The line and column (both 1-based, the column in bytes) where [t] starts *)
val start_line_and_column : t -> int * int
