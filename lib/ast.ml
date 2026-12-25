open! Core

type expr = Types.expr =
  { desc : expr_desc
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  }
[@@deriving sexp_of]

and expr_desc = Types.expr_desc =
  | Lit of Types.value
  | Ident of Ident.t
  | Var of
      { ident : Ident.t
      ; depth : int
      ; index : int
      }
  | With_var of
      { ident : Ident.t
      ; withs : int iarray
      }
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
      ; args_loc : Location.t [@sexp_drop_if Fn.const true]
      (** The parameters, up to and including the colon: where the function is defined,
          for errors *)
      }
  | List of expr iarray
  | Attrset of attrset_expr
  | Attrset_resolved of
      { layout : layout
      ; recursive : bool
      }
  | Let_resolved of
      { layout : layout
      ; body : expr
      }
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
[@@deriving sexp_of]

and layout = Types.layout =
  { static : static_binding iarray
  ; inherit_sources : expr iarray
  ; dynamic : dynamic_binding iarray
  ; origin : (Types.origin[@sexp.opaque]) [@sexp_drop_if Fn.const true]
  }
[@@deriving sexp_of]

and static_binding = Types.static_binding =
  { name : Ident.t
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  ; value : binding_value
  }
[@@deriving sexp_of]

and dynamic_binding = Types.dynamic_binding =
  { attr : attr
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  ; value : binding_value
  }
[@@deriving sexp_of]

and binding_value = Types.binding_value =
  | Value of expr
  | Inherited of expr
  | Inherited_from of
      { source : int
      ; source_loc : Location.t [@sexp_drop_if Fn.const true]
      ; loc : Location.t [@sexp_drop_if Fn.const true]
      }
  | Nested of
      { plain : plain or_null
      ; nested_loc : Location.t [@sexp_drop_if Fn.const true]
      ; attrs : layout
      }
[@@deriving sexp_of]

and plain = Types.plain =
  { value : expr
  ; loc : Location.t [@sexp_drop_if Fn.const true]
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
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  (** The location of the name, for errors *)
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
  ; loc : Location.t [@sexp_drop_if Fn.const true]
  ; default : expr or_null
  }
[@@deriving sexp_of]

and formals = Types.formals =
  { formals : formal iarray
  ; ellipsis : bool
  ; as_ : Ident.t or_null
  }
[@@deriving sexp_of]

let[@inline] rec uncurry_lambda (expr : expr) : expr =
  match expr.desc with
  | Lam { args; body; args_loc } ->
    (match (uncurry_lambda body).desc with
     | Lam { args = body_args; body; args_loc = body_args_loc } ->
       { expr with
         desc =
           Lam
             { args = Iarray.concat [: args; body_args :]
             ; body
             ; args_loc = { args_loc with end_ = body_args_loc.end_ }
             }
       }
     | _ -> expr)
  | _ -> expr
;;
