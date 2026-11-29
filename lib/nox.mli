@@ portable

open! Core
open! Async
module Ast = Ast
module Ident = Ident
module Value = Value
module Parser = Parser
module Eval_context = Eval.Context

val eval : Parallel.t @ local -> context:Eval_context.t -> Ast.expr -> Value.t
val command : Command.t @@ nonportable
