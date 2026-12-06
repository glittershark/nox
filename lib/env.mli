@@ portable

open! Core
open! Import

type t = Types.env

val create : directory:File_path.Absolute.t -> t
val set : t -> ident:Ident.t -> value:Value.t -> t
val add_with : t -> attrs:Value.t -> t
val merge : t -> Value.t Ident.Map.t -> t

(** Find a value bound by [let], a function argument, or a recursive attrset, but not by
    [with]. Never forces anything. *)
val find_bound : t -> ident:Ident.t -> Value.t or_null

val find : Parallel.t @ local -> t -> ident:Ident.t -> Value.t or_null
val find_exn : Parallel.t @ local -> t -> ident:Ident.t -> Value.t
val directory : t -> File_path.Absolute.t
