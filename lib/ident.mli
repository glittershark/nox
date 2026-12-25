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

(** A string literal for [s], escaped as Nix prints it *)
val string_literal : string -> string

(** Ordered by name. [equal], [=] and [<>] only compare ids. *)
include%template Comparable.S_plain [@modality portable] with type t := t

(** Fixed tables from identifiers, indexed directly by id. Ids are allocated sequentially,
    so a table of identifiers interned together, like at startup, is small and dense. *)
module Id_table : sig
  type ident := t
  type ('a : value non_float) t : immutable_data with 'a

  val empty : 'a t

  (** Raises if an identifier appears more than once *)
  val of_alist_exn : (ident * 'a) list -> 'a t

  val find : 'a t -> ident -> 'a or_null
end

(** Identifiers used by the evaluator, interned once at startup *)
module Predef : sig
  val all : t
  val all_outputs : t
  val args : t
  val builder : t
  val column : t
  val content_addressed : t
  val dirty_rev : t
  val dirty_short_rev : t
  val drv_attrs : t
  val drv_path : t
  val file : t
  val functor_ : t
  val hash : t
  val hash_algo : t
  val ignore_nulls : t
  val impure : t
  val json : t
  val key : t
  val last_modified : t
  val last_modified_date : t
  val line : t
  val name : t
  val nar_hash : t
  val operator : t
  val out_path : t
  val output_hash : t
  val output_hash_algo : t
  val output_hash_mode : t
  val output_name : t
  val outputs : t
  val path : t
  val prefix : t
  val rev : t
  val rev_count : t
  val right : t
  val short_rev : t
  val start_set : t
  val structured_attrs : t
  val submodules : t
  val success : t
  val system : t
  val to_hash_format : t
  val to_string : t
  val type_ : t
  val value : t
  val version : t
  val wrong : t
end
