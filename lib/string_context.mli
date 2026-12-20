@@ portable

open! Core

(** String contexts *)

module Element : sig
  type t =
    | Opaque of { path : Store_path.t }
    (** A store path, such as a source copied to the store *)
    | Drv_deep of { drv_path : Store_path.t }
    (** A derivation and all of its outputs, recursively *)
    | Built of
        { drv_path : Store_path.t
        ; output : string
        } (** One output of a derivation *)
  [@@deriving compare, equal, sexp_of, quickcheck]

  (** Nix's encoding, as in error messages: the path, ["=drv_path"] or
      ["!output!drv_path"] *)
  val to_string : t -> string
end

(** Never empty: a string without context has [Null] instead *)
type t : immutable_data [@@deriving equal, sexp_of, quickcheck]

(** [Null] if [elements] is empty *)
val of_list : Element.t list -> t or_null

val union : t -> t -> t

(** [union], where [Null] is no context *)
val union_or_null : t or_null -> t or_null -> t or_null

(** In order, without duplicates *)
val elements : t -> Element.t iarray

val first : t -> Element.t

(** The elements for one path *)
module By_path : sig
  type t =
    { path : Store_path.t
    ; opaque : bool (** Whether there's an [Opaque] element for [path] *)
    ; drv_deep : bool (** Whether there's a [Drv_deep] element for [path] *)
    ; outputs : string iarray (** The outputs of [Built] elements for [path], in order *)
    }
end

(** The elements grouped by path, in order of path *)
val by_path : t -> By_path.t iarray

(** The inverse of [by_path]. Paths and outputs can be in any order, with duplicates, but
    this is faster if paths and each path's outputs are in order without duplicates.
    [Null] if there are no elements. *)
val of_by_path : By_path.t iarray -> t or_null
