@@ portable

open! Core

(** Where the attributes of an attrset are defined, for [builtins.unsafeGetAttrPos].

    Attributes don't have positions themselves. Instead, each attrset has an origin, which
    describes how it was made, and an attribute's position is only worked out when it's
    asked for.

    An origin can describe attributes that its attrset doesn't have, such as after
    [removeAttrs], so only names that are in the attrset can be looked up. *)
type t = Types.origin =
  | Unknown (** No attribute has a position *)
  | Same of Location.t (** Every attribute is defined here *)
  | Literal of Ast.static_binding iarray (** The bindings of an attrset, sorted by name *)
  | Formals of Ast.formals (** [builtins.functionArgs] of a function with these formals *)
  | Located of
      { locations : Location.t Ident.Map.t
      ; rest : t (** For the names that aren't in [locations] *)
      }
  | Update of
      { left : t
      ; right : Types.attrs
      (** Attributes with these names are from here, even if they have no position *)
      ; size : int (** About how many attributes this retains *)
      } (** [left // right] *)

(** Where the attribute [ident] is defined, or [Null] if that isn't known. [ident] must be
    in the attrset. *)
val find : t -> Ident.t -> Location.t or_null

(** The origin of [left // right], whose attributes are [result].

    This retains [right], including any attributes that are overwritten by a later [//].
    Once that's much more than the size of [result], the locations are looked up instead,
    so that a loop doing [acc // { ... }] retains a bounded amount. *)
val update : left:Types.attrs -> right:Types.attrs -> Types.value Ident.Map.t -> t
