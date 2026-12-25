@@ portable

open! Core

type expr = Types.expr =
  { desc : expr_desc
  ; loc : Location.t
  }
[@@deriving sexp_of]

and expr_desc = Types.expr_desc =
  | Lit of Types.value
  | Ident of Ident.t
  (** An identifier as parsed. [Resolve] replaces it with [Var], [With_var], or a [Lit] of
      a toplevel value, so the evaluator never sees it. *)
  | Var of
      { ident : Ident.t
      ; depth : int
      ; index : int
      }
  (** A variable bound by a [let], a function argument or a recursive attrset: slot
      [index] of the frame [depth] frames out from the current one *)
  | With_var of
      { ident : Ident.t
      ; withs : int iarray
      }
  (** A variable that isn't bound lexically, nor at the toplevel, so it's looked up in the
      attrsets of the enclosing [with]s, which are in the frames at the depths in [withs],
      innermost first. It's undefined if [withs] is empty or none of them has it. *)
  | String_lit of { parts : string_part iarray }
  | Path_lit of { parts : string_part iarray }
  | Bin_op of
      { lhs : expr
      ; op : bin_op
      ; rhs : expr
      }
  | Has_attr of
      { scrutinee : expr
      ; attr_path : attr_path
      }
  | Not of expr
  | Negate of expr
  | If of
      { cond : expr
      ; then_ : expr
      ; else_ : expr
      }
  | Apply of
      { func : expr
      ; args : expr iarray
      }
  | Let of
      { bindings : bindings
      ; body : expr
      }
  | Lam of
      { args : argument iarray
      ; body : expr
      ; args_loc : Location.t
      (** The parameters, up to and including the colon: where the function is defined,
          for errors *)
      }
  | List of expr iarray
  | Attrset of attrset_expr
  | Attrset_resolved of
      { layout : layout
      ; recursive : bool
      } (** An [Attrset] after [Resolve] *)
  | Let_resolved of
      { layout : layout
      ; body : expr
      } (** A [Let] after [Resolve] *)
  | Select of
      { source : expr
      ; path : attr_path
      ; default : expr or_null
      }
  | With of
      { attrs : expr
      ; body : expr
      }
  | Assert of
      { cond : expr
      ; body : expr
      }
[@@deriving sexp_of]

and string_part = Types.string_part =
  | Lit of string
  | Interp of expr
[@@deriving sexp_of]

and attrset_expr = Types.attrset_expr =
  { attrs : bindings
  ; recursive : bool
  }
[@@deriving sexp_of]

and bindings = binding iarray [@@deriving sexp_of]

and binding = Types.binding =
  | Plain of (attr_path * expr)
  | Inherit of attr iarray
  | Inherit_from of
      { from : expr
      ; attrs : attr iarray
      }

(** The bindings of an attrset or a [let] after [Resolve], grouped by name, so that
    evaluating them only has to make their values *)
and layout = Types.layout =
  { static : static_binding iarray
  (** The bindings with static names, sorted by name without duplicates. In a recursive
      attrset or a [let], slot [i] of its frame is [static.(i)]. *)
  ; inherit_sources : expr iarray
  (** The [e] of each [inherit (e) ...], evaluated once for all of its names *)
  ; dynamic : dynamic_binding iarray
  (** The bindings whose first name is dynamic, in order. They're added after the static
      ones, and aren't merged with any other binding. *)
  ; origin : Types.origin
  (** Where the static bindings are defined, made once for every attrset with this layout *)
  }
[@@deriving sexp_of]

and static_binding = Types.static_binding =
  { name : Ident.t
  ; loc : Location.t (** The start of the first [name = e] or [name.rest = e] *)
  ; value : binding_value
  }
[@@deriving sexp_of]

and dynamic_binding = Types.dynamic_binding =
  { attr : attr
  ; loc : Location.t (** The start of the whole attribute path *)
  ; value : binding_value
  }
[@@deriving sexp_of]

and binding_value = Types.binding_value =
  | Value of expr
  (** [name = e], evaluated in the attrset's scope. Of several, the last is used. *)
  | Inherited of expr (** [inherit name]: [name], looked up in the enclosing scope *)
  | Inherited_from of
      { source : int (** The index in [inherit_sources] *)
      ; source_loc : Location.t (** That source's, for errors *)
      ; loc : Location.t (** The name's, for errors *)
      } (** [inherit (e) name] *)
  | Nested of
      { plain : plain or_null
      (** The last [name = e], if there is one: its value must be an attrset, which the
          nested bindings are added to *)
      ; nested_loc : Location.t
      (** The first nested binding's name, for the error if [plain] isn't an attrset *)
      ; attrs : layout
      (** The bindings [name.rest = e], as the non-recursive attrset [{ rest = e; }] *)
      } (** Bindings [name.rest = e], which make the attrset [name] *)
[@@deriving sexp_of]

and plain = Types.plain =
  { value : expr
  ; loc : Location.t (** The name's *)
  }
[@@deriving sexp_of]

and bin_op = Types.bin_op =
  | Eq
  | Neq
  | Less
  | Greater
  | Less_equal
  | Greater_equal
  | And
  | Or
  | Imply
  | Update
  | Plus
  | Minus
  | Mul
  | Div
  | Concat
[@@deriving sexp_of]

and attr = Types.attr =
  { name : attr_name
  ; loc : Location.t (** The location of the name, for errors *)
  }
[@@deriving sexp_of]

and attr_name = Types.attr_name =
  | Ident_attr of Ident.t
  | String_attr of string_part iarray
[@@deriving sexp_of]

and attr_path = attr iarray [@@deriving sexp_of]

and argument = Types.argument =
  | Plain of Ident.t
  | Formals of formals
[@@deriving sexp_of]

and formal = Types.formal =
  { name : Ident.t
  ; loc : Location.t (** The name's *)
  ; default : expr or_null
  }
[@@deriving sexp_of]

and formals = Types.formals =
  { formals : formal iarray
  ; ellipsis : bool
  ; as_ : Ident.t or_null
  }
[@@deriving sexp_of]

val uncurry_lambda : expr -> expr
