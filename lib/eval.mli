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

(** [loc] is the location of the application, where errors are reported *)
val apply
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> Value.t iarray
  -> Value.t

(** Coerce a value to a string. This is nix's [EvalState::coerceToString]. *)
val coerce_to_string
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> kind:Value.Coercion_kind.t
  -> Value.t
  -> string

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

(** Raise the error for accessing a nonexistent attribute from an attribute set *)
val raise_attribute_missing : loc:Location.t -> Ident.t -> 'a
