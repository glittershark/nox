@@ portable

open! Core
open! Import

val builtins : Value.t
val add_to_env : Env.t -> Env.t

(** Whether trace messages (from [builtins.trace]) should be printed. *)
val print_traces : bool Dynamic.t

module (Private @@ nonportable) : sig @@ portable
  val set_import
    :  (Parallel.t @ local -> store:Store.t -> File_path.Absolute.t -> Value.t) @ portable
    -> unit
    @@ nonportable
end
