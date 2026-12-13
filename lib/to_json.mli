@@ portable

open! Core
open! Import

(** {!to_json}, before it's serialised *)
val to_jsonaf
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> #(Jsonaf.t * String_context.t or_null)

(** Serialise JSON with Nix's escapes and number formatting *)
val to_string : Jsonaf.t -> string

(** [builtins.toJSON]: [value] as JSON, with the context of every string in it. Paths are
    added to the store, and give their store paths. An attrset with [__toString] is
    coerced to a string, and one with [outPath] is replaced by its [outPath]. *)
val to_json
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> #(string * String_context.t or_null)
