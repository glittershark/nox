@@ portable

open! Core
open! Import

type t = Types.env

val create : directory:File_path.Absolute.t -> t
val set : t -> ident:Ident.t -> value:Value.t -> t

(** The values bound by [let], function arguments and recursive attrsets, which can be
    updated with [Ident.Id_map.set] and put back with [with_bindings] to bind several
    without copying [t] for each *)
val bindings : t -> Value.t Ident.Id_map.t

val with_bindings : t -> Value.t Ident.Id_map.t -> t
val add_with : t -> attrs:Value.t -> t

(** Set the outermost scope, which is searched after every other lexical scope, but before
    [with]s *)
val with_toplevel : t -> Value.t Ident.Id_table.t -> t

val merge : t -> Value.t Ident.Map.t -> t

(** Find a value bound by [let], a function argument, a recursive attrset, or the
    toplevel, but not by [with]. Never forces anything. *)
val find_bound : t -> ident:Ident.t -> Value.t or_null

(** Find a value bound by anything, including [with], forcing the attrsets of [with]s as
    necessary. Errors, like a [with] of something other than an attrset, and an unbound
    identifier for [find_exn], are raised at [loc], the location of the identifier. *)
val find : Parallel.t @ local -> t -> loc:Location.t -> ident:Ident.t -> Value.t or_null

val find_exn : Parallel.t @ local -> t -> loc:Location.t -> ident:Ident.t -> Value.t
val directory : t -> File_path.Absolute.t
