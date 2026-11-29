@@ portable

open! Core
open! Import

module Context : sig
  type t = { directory : File_path.Absolute.t } [@@deriving sexp_of, fields ~getters]

  val create : directory:File_path.Absolute.t -> t
end

module Env = Env

val eval : Parallel.t @ local -> context:Context.t -> env:Env.t -> Ast.expr -> Value.t
