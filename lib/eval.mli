@@ portable

open! Core
open! Import

(** Errors are raised as [Diagnostic.Error], located at the expression being evaluated
    when they happened *)
val eval : Parallel.t @ local -> env:Env.t -> Ast.expr -> Value.t

(** [loc] is the location of the expression that evaluated to the function *)
val maybe_autocall
  :  Parallel.t @ local
  -> loc:Location.t
  -> Value.t
  -> args:Value.t Ident.Map.t
  -> Value.t

(** [loc] is the location of the application, where errors are reported. The arguments are
    global, in an array that can be on the stack. *)
val apply
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> Value.t global iarray @ local
  -> Value.t

val apply1
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> Value.t
  -> Value.t

(** Coerce a value to a string, ignoring its context. This is nix's
    [EvalState::coerceToString]. *)
val coerce_to_string
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> kind:Value.Coercion_kind.t
  -> Value.t
  -> string

(** Like [coerce_to_string], but returns a string value, [String] or
    [String_with_context]. A string is returned as it is, without allocating. *)
val coerce_to_string_value
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> kind:Value.Coercion_kind.t
  -> Value.t
  -> Value.t

(** Like [coerce_to_string], but also returns the string's context *)
val coerce_to_string_with_context
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> kind:Value.Coercion_kind.t
  -> Value.t
  -> #(string * String_context.t or_null)

(** Coerce a value to an absolute path: a path, or a string (or something that coerces to
    one without copying anything to the store) that starts with [/]. [.] and [..] in a
    string are resolved without looking at the filesystem. This is nix's
    [EvalState::coerceToPath]. *)
val coerce_to_path
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> File_path.Absolute.t

(** [coerce_to_path], and the context of the string that was coerced, if it was a string
    with context *)
val coerce_to_path_with_context
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> #(File_path.Absolute.t * String_context.t or_null)
