@@ portable

open! Core
open! Import

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
