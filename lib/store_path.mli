@@ portable

open! Core

(** Utilities for working with store paths *)

(** If [path] is a valid store path, the path without [.], [..] or repeated slashes. A
    valid store path has a store path's syntax, in [/nix/store], but doesn't necessarily
    exist. *)
val parse : string -> string or_null

(** Whether a store path is a derivation, which is true if its name ends in [.drv] *)
val is_derivation : string -> bool
