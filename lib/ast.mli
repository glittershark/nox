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
  | Inherit_resolved of
      { attrs : attr iarray
      ; values : expr iarray
      }
  (** An [Inherit] after [Resolve]: [values] are the attrs looked up in the scope
      enclosing the attrset or [let] *)
  | Inherit_from of
      { from : expr
      ; attrs : attr iarray
      }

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
