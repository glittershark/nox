@@ portable

open! Core
open! Import

val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t
val maybe_autocall : Parallel.t @ local -> Value.t -> args:Value.t Ident.Map.t -> Value.t
val apply : Parallel.t @ local -> env:Env.t -> Value.t -> Value.t iarray -> Value.t

(** Coerce a value to a string. This is nix's [EvalState::coerceToString]. *)
val coerce_to_string
  :  Parallel.t @ local
  -> env:Env.t
  -> kind:Value.Coercion_kind.t
  -> Value.t
  -> string
