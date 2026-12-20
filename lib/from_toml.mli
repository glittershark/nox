@@ portable

open! Core
open! Import

(** [builtins.fromTOML]: the value that a TOML document describes. Tables become attrsets
    and arrays become lists. Dates and times are an error.

    A big document is cut into parts at table headers, and the parts are parsed in
    parallel. The value, or the error, is the same as from parsing it in order. *)
val from_toml : Parallel.t @ local -> loc:Location.t -> string -> Value.t

module For_testing : sig
  (** [from_toml], without cutting the document into parts *)
  val sequential : loc:Location.t -> string -> Value.t

  (** [from_toml], with parts of at least [part_length] bytes *)
  val in_parts
    :  Parallel.t @ local
    -> loc:Location.t
    -> part_length:int
    -> string
    -> Value.t
end
