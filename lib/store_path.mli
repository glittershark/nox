@@ portable

open! Core

(** Utilities for working with store paths *)

(** The directory that store paths are in, [/nix/store] *)
val store_dir : string

(** If [path] is a valid store path, the path without [.], [..] or repeated slashes. A
    valid store path has a store path's syntax, in [/nix/store], but doesn't necessarily
    exist. *)
val parse : string -> string or_null

(** Whether a store path is a derivation, which is true if its name ends in [.drv] *)
val is_derivation : string -> bool

(** Names of store paths, the part after the hash *)
module Name : sig
  (** An error message for why [name] isn't valid as the name of a store path, or [Null]
      if it is valid *)
  val error : string -> string or_null
end

(** A store path without the store directory *)
val base_name : string -> string

(** Nix's [makeStorePath]: the store path for [name], made from [type_] and [hash] *)
val make
  :  type_:string @ local
  -> hash:Nix_hash.t @ local
  -> name:string @ local
  -> string

(** Nix's [makeTextPath]: the store path of a text file named [name], with [contents],
    which refers to the store paths in [references], which are sorted, without duplicates *)
val make_text : name:string -> contents:string -> references:string iarray -> string
