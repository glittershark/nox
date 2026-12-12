@@ portable

open! Core

(** PROTOTYPE: a string with a context, in a single block. The block is a mixed block
    whose first field is the context, followed by the bytes, unscanned, laid out like an
    OCaml string's. See [nix_string_stubs.c].

    This isn't used by the evaluator yet. It's here to measure against representing
    strings as an OCaml [string] plus a separate context field. *)

module Context : sig
  (** A placeholder for real string context: the store paths a string refers to *)
  type t : immutable_data

  val of_list : string list -> t
  val to_list : t -> string list
end

type t : immutable_data

val of_string : ?context:Context.t -> string -> t
val to_string : t -> string
val context : t -> Context.t or_null
val length : t -> int

(** [unsafe_get t i] is the [i]th byte, without checking that [i] is in bounds *)
val unsafe_get : t -> int -> char

(** The context of the result is [context], since combining contexts isn't implemented *)
val concat : ?context:Context.t -> t -> t -> t

(** Raises if [pos] and [len] aren't in bounds *)
val sub : ?context:Context.t -> t -> pos:int -> len:int -> t

val equal : t -> t -> bool

(** Compares bytes, ignoring contexts *)
val compare : t -> t -> int
