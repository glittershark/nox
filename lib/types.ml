open! Core
open! Ox
open! Import

(* Value *)

type value =
  | Null
  | True
  | False
  | Integer of i64
  | Float of float
  | String of string
  | String_with_context of
      { s : string
      ; context : String_context.t
      }
  | Path of File_path.Absolute.t
  | Attrs of attrs
  | List of value iarray
  | Lambda of lambda
  | Builtin of builtin
  | Thunk of { mutable state : value Thunk.repr [@atomic] }

and attrs =
  #{ attrs : value Ident.Map.t
   ; origin : origin
   }

(* Where the attributes of an attrset are defined: see [Origin] *)
and origin =
  | Unknown
  | Same of Location.t
  | Literal of static_binding iarray
  | Formals of formals
  | Located of
      { locations : Location.t Ident.Map.t
      ; rest : origin
      }
  | Update of
      { left : origin
      ; right : attrs
      ; size : int
      }

and lambda =
  { args : argument iarray
  ; body : expr
  ; env : (env[@sexp.opaque])
  ; loc : Location.t
  }

and builtin =
  | Builtin1 of
      { name : Ident.t
      ; impl : Parallel.t @ local -> env:env -> loc:Location.t -> value -> value
        @@ portable
      }
  | Builtin2 of
      { name : Ident.t
      ; impl :
          Parallel.t @ local -> env:env -> loc:Location.t -> #(value * value) -> value
        @@ portable
      }
  | Builtin3 of
      { name : Ident.t
      ; impl :
          Parallel.t @ local
          -> env:env
          -> loc:Location.t
          -> #(value * value * value)
          -> value
        @@ portable
      }

(* Env *)
and env =
  | Root of
      { toplevel : (value Ident.Id_table.t[@sexp.opaque])
      ; directory : File_path.Absolute.t
      ; store : (Store.t[@sexp.opaque])
      }
  | Frame1 of
      { value : value
      ; parent : env
      }
  | Frame of
      { values : value iarray
      ; parent : env
      }

(* Ast *)
and expr =
  { desc : expr_desc
  ; loc : Location.t
  }

and expr_desc =
  | Lit of value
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
      ; args_loc : Location.t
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

and string_part =
  | Lit of string
  | Interp of expr

and attrset_expr =
  { attrs : bindings
  ; recursive : bool
  }

and bindings = binding iarray

and binding =
  | Plain of (attr_path * expr)
  | Inherit of attr iarray
  | Inherit_from of
      { from : expr
      ; attrs : attr iarray
      }

and layout =
  { static : static_binding iarray
  ; inherit_sources : expr iarray
  ; dynamic : dynamic_binding iarray
  ; origin : origin
  }

and static_binding =
  { name : Ident.t
  ; loc : Location.t
  ; value : binding_value
  }

and dynamic_binding =
  { attr : attr
  ; loc : Location.t
  ; value : binding_value
  }

and binding_value =
  | Value of expr
  | Inherited of expr
  | Inherited_from of
      { source : int
      ; source_loc : Location.t
      ; loc : Location.t
      }
  | Nested of
      { plain : plain or_null
      ; nested_loc : Location.t
      ; attrs : layout
      }

and plain =
  { value : expr
  ; loc : Location.t
  }

and bin_op =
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

and attr =
  { name : attr_name
  ; loc : Location.t
  }

and attr_name =
  | Ident_attr of Ident.t
  | String_attr of string_part iarray

and attr_path = attr iarray

and argument =
  | Plain of Ident.t
  | Formals of formals

and formal =
  { name : Ident.t
  ; loc : Location.t
  ; default : expr or_null
  }

and formals =
  { formals : formal iarray
  ; ellipsis : bool
  ; as_ : Ident.t or_null
  }

let rec sexp_of_value : value -> Sexp.t = function
  | Null -> Atom "Null"
  | True -> Atom "True"
  | False -> Atom "False"
  | Integer i -> List [ Atom "Integer"; [%sexp_of: i64] i ]
  | Float f -> List [ Atom "Float"; [%sexp_of: float] f ]
  | String s -> List [ Atom "String"; [%sexp_of: string] s ]
  | String_with_context { s; context } ->
    List
      [ Atom "String_with_context"
      ; List [ Atom "s"; [%sexp_of: string] s ]
      ; List [ Atom "context"; [%sexp_of: String_context.t] context ]
      ]
  | Path p -> List [ Atom "Path"; [%sexp_of: File_path.Absolute.t] p ]
  | Attrs #{ attrs; origin = _ } ->
    List
      [ Atom "Attrs"
      ; List [ List [ Atom "attrs"; [%sexp_of: value Ident.Map.t] attrs ] ]
      ]
  | List l -> List [ Atom "List"; [%sexp_of: value iarray] l ]
  | Lambda _ -> List [ Atom "Lambda"; Atom "<opaque>" ]
  | Builtin
      ( Builtin1 { name; impl = _ }
      | Builtin2 { name; impl = _ }
      | Builtin3 { name; impl = _ } ) -> List [ Atom "Builtin"; [%sexp_of: Ident.t] name ]
  | Thunk thunk -> List [ Atom "Thunk"; Thunk.sexp_of_repr sexp_of_value thunk.state ]
;;

let rec sexp_of_env : env -> Sexp.t = function
  | Root { toplevel = _; directory; store = _ } ->
    List
      [ Atom "Root"
      ; List [ Atom "toplevel"; Atom "<opaque>" ]
      ; List [ Atom "directory"; [%sexp_of: File_path.Absolute.t] directory ]
      ; List [ Atom "store"; Atom "<opaque>" ]
      ]
  | Frame1 { value; parent } ->
    List
      [ Atom "Frame1"
      ; List [ Atom "value"; sexp_of_value value ]
      ; List [ Atom "parent"; sexp_of_env parent ]
      ]
  | Frame { values; parent } ->
    List
      [ Atom "Frame"
      ; List [ Atom "values"; [%sexp_of: value iarray] values ]
      ; List [ Atom "parent"; sexp_of_env parent ]
      ]
;;
