@@ portable

open! Core
open! Import

(** [builtins.toJSON]: [value] as JSON, with the context of every string in it. Paths are
    added to the store, and give their store paths. An attrset with [__toString] is
    coerced to a string, and one with [outPath] is replaced by its [outPath]. *)
val to_json
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> #(string * String_context.t or_null)
