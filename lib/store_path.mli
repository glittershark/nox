@@ portable

open! Core

(** Utilities for working with store paths *)

(** The directory that store paths are in, [/nix/store] *)
val store_dir : string

(** A store path: [/nix/store], a slash, a hash of 32 characters in Nix's base 32, a dash,
    and a valid {!Name}, without [.], [..] or repeated slashes. It has a store path's
    syntax, but doesn't necessarily exist.

    It's the whole path as a string, so {!to_string} is free. Store paths compare as their
    strings do. Generated paths have one character repeated for a hash, so that equal
    paths are likely. *)
type t : immutable_data = private string
[@@deriving equal ~localize, hash, sexp_of, quickcheck]

val compare : t @ local -> t @ local -> int [@@zero_alloc]

(** If [path] is a valid store path, the path without [.], [..] or repeated slashes *)
val parse : string -> t or_null

(** The store path that [path] is, or is in. [path] must be without [.], [..] or repeated
    slashes. *)
val containing : string -> t or_null

(** [parse], raising if [path] isn't a valid store path, for paths written in tests *)
val of_string_exn : string -> t

val to_string : t -> string

(** Whether a store path is a derivation, which is true if its name ends in [.drv] *)
val is_derivation : t @ local -> bool

(** Names of store paths, the part after the hash *)
module Name : sig
  (** An error message for why [name] isn't valid as the name of a store path, or [Null]
      if it is valid *)
  val error : string @ local -> string or_null

  (** Whether a store path with this name is a derivation: whether it ends in [.drv] *)
  val is_derivation : string @ local -> bool
end

(** A store path without the store directory *)
val base_name : t @ local -> string

(** Nix's [makeStorePath]: the store path for [name], made from [type_] and [hash]. Raises
    a diagnostic at [loc] if [name] isn't valid in a store path. *)
val make
  :  loc:Location.t
  -> type_:string @ local
  -> hash:Nix_hash.t @ local
  -> name:string @ local
  -> t

(** Nix's [makeTextPath]: the store path of a text file named [name], with [contents],
    which refers to the store paths in [references], which are sorted, without duplicates.
    Raises a diagnostic at [loc] if [name] isn't valid in a store path. *)
val make_text
  :  loc:Location.t
  -> name:string @ local
  -> contents:string @ local
  -> references:t iarray @ local
  -> t

(** [make_text], given the SHA-256 of the contents *)
val make_text_of_hash
  :  loc:Location.t
  -> name:string @ local
  -> contents_hash:Nix_hash.t @ local
  -> references:t iarray @ local
  -> t
