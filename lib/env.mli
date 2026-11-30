@@ portable

open! Core
open! Import

type t : value mod contended portable

val empty : t
val set : t -> ident:Ident.t -> value:Value.t -> t
val add_with : t -> attrs:Value.t -> t
val merge : t -> Value.t Ident.Map.t -> t
val find : Parallel.t @ local -> t -> ident:Ident.t -> Value.t or_null
val find_exn : Parallel.t @ local -> t -> ident:Ident.t -> Value.t
