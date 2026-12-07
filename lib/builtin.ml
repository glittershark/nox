open! Core
open! Import

type ('arg : any) fn =
  Parallel.t @ local -> env:Types.env -> loc:Location.t -> 'arg -> Types.value
[@@deriving sexp_of]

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
[@@deriving sexp_of]

let quickcheck_observer = Quickcheck.Observer.singleton ()
let quickcheck_shrinker = Quickcheck.Shrinker.empty ()

(* .. *)

let make1 name impl = Builtin1 { name; impl }
let make2 name impl = Builtin2 { name; impl }
let make3 name impl = Builtin3 { name; impl }

let name = function
  | Builtin1 { name; impl = _ } -> name
  | Builtin2 { name; impl = _ } -> name
  | Builtin3 { name; impl = _ } -> name
;;

let arity = function
  | Builtin1 _ -> #1s
  | Builtin2 _ -> #2s
  | Builtin3 _ -> #3s
;;
