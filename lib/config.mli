@@ portable

(** Facts about the platform nox is built for, generated at build time by
    gen_config/gen_config.exe *)

(** The value of [builtins.currentSystem], like ["x86_64-linux"]. [Null] if the platform
    isn't one we know the name of. *)
val current_system : string or_null
