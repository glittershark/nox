@@ portable

open! Core
open! Import
open! Ox

type ('arg : any) fn :=
  Parallel.t @ local -> env:Types.env -> loc:Location.t -> 'arg -> Types.value

type t = Types.builtin =
  | Builtin1 of
      { name : Ident.t
      ; impl : Types.value fn @@ portable
      }
  | Builtin2 of
      { name : Ident.t
      ; impl : #(Types.value * Types.value) fn @@ portable
      }
  | Builtin3 of
      { name : Ident.t
      ; impl : #(Types.value * Types.value * Types.value) fn @@ portable
      }
[@@deriving sexp_of, quickcheck ~observer ~shrinker]

val make1 : Ident.t -> Types.value fn @ portable -> t
val make2 : Ident.t -> #(Types.value * Types.value) fn @ portable -> t
val make3 : Ident.t -> #(Types.value * Types.value * Types.value) fn @ portable -> t

(** {2 Getters} *)

val name : t -> Ident.t
val arity : t -> i8
