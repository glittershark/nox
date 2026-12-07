@@ portable

open! Core
open! Import

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
val maybe_autocall : Parallel.t @ local -> Value.t -> args:Value.t Ident.Map.t -> Value.t
val apply : Parallel.t @ local -> env:Env.t -> Value.t -> Value.t iarray -> Value.t
