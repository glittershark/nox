@@ portable

open! Core
open! Async
module Ast = Ast
module Location = Location
module Ident = Ident
module Value = Value
module Parser = Parser
module Diagnostic = Diagnostic
module Report = Report

module Env : sig
  type t = Types.env

  val create : directory:File_path.Absolute.t -> t
  val with_builtins : t -> t
end

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
val command : Command.t @@ nonportable
