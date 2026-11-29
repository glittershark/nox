@@ portable

open! Core
open! Import
module Env = Env

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
