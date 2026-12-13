@@ portable

open! Core
open! Import

(** Work out what each identifier in a parsed expression refers to, for an expression
    evaluated in an environment with no frames (a [Root]), whose toplevel is [toplevel].

    - A variable bound by a function argument, a [let] or a recursive attrset becomes a
      [Var] of its frame and slot. Function arguments get a frame each. The slots of a
      [let] or a recursive attrset are its attributes with static names, in [Ident.Map]
      order, and the slots of formals are the formals in order, then any [@] name.
    - Otherwise, a toplevel identifier becomes a [Lit] of its value.
    - Otherwise, it becomes a [With_var] of the enclosing [with]s.

    [inherit]s become [Inherit_resolved]s, and attribute names written as strings without
    interpolation become [Ident_attr]s.

    Raises a diagnostic for a [let] binding with a dynamic name. *)
val expr : toplevel:Value.t Ident.Id_table.t -> Ast.expr -> Ast.expr
