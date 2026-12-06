@@ portable

open! Core
open! Import

val builtins : Value.t
val add_to_env : Env.t -> Env.t

module (Private @@ nonportable) : sig @@ portable
  val set_import
    :  (Parallel.t @ local -> File_path.Absolute.t -> Value.t) @ portable
    -> unit
    @@ nonportable
end
