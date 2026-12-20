@@ portable

open! Core
module Ast = Ast
module Location = Location
module Ident = Ident

module Value : sig
  include module type of struct
    include Value
  end

  module String_context = String_context
end

module Parser = Parser
module Diagnostic = Diagnostic
module Report = Report
module Nix_hash = Nix_hash
module Store_path = Store_path
module Store = Store
module From_toml = From_toml

module Env : sig
  type t = Types.env

  val create : directory:File_path.Absolute.t -> store:Store.t -> t
  val with_builtins : t -> t
end

module Config : sig
  val print_traces : bool Dynamic.t
end

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
val command : Command.t @@ nonportable
