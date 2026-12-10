@@ portable

open! Core

(** Identifiers are interned: [of_string] returns the same [t] for the same name, so
    identifiers can be compared for equality by id instead of by name. *)
type t : immutable_data [@@deriving quickcheck, sexp_of]

val of_string : string -> t

(** The identifier's name, unquoted *)
val name : t -> string

(** The identifier as it would be written in Nix source, quoted if necessary *)
val to_string : t -> string

(** Ordered by name *)
include%template Comparable.S_plain [@modality portable] with type t := t

(** Ordered by an arbitrary but fixed order that's cheaper to compare than [compare]. For
    maps whose order is never observed, like environments. *)
module By_id : Comparator.S [@modality portable] with type t = t
