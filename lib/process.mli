@@ portable

open! Core
open! Import

(** Run [prog] with [args], with [env] added to its environment, wait for it to exit, and
    return what it wrote to stdout.

    If it can't be run or it fails, this returns an error message. If it wrote to stderr,
    that message is the last line of what it wrote, without an [error:] prefix. That's the
    error itself when [prog] is one of Nix's programs. *)
val run
  :  prog:string
  -> args:string list
  -> ?env:(string * string) list
  -> unit
  -> (string, string) Result.t
