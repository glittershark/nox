@@ portable

open! Core
open! Import

(** An environment is a chain of frames, one for each enclosing scope that binds
    variables, which can be either a function argument, a [let], a recursive attrset or a
    [with]. [Resolve] works out which frame and slot each variable refers to, so finding a
    variable needs no names. The [Root] environment holds common environment for an entire
    file, including the [Store.t] and the directory the file is in. *)
type t = Types.env =
  | Root of
      { toplevel : Value.t Ident.Id_table.t
      ; directory : File_path.Absolute.t
      ; store : Store.t
      }
  | Frame1 of
      { value : Value.t
      ; parent : t
      } (** A frame with one slot, which avoids allocating an array *)
  | Frame of
      { values : Value.t iarray
      ; parent : t
      }

val create : directory:File_path.Absolute.t -> store:Store.t -> t

(** Set the toplevel of a root, which is searched after every lexical scope, but before
    [with]s. Raises if [t] isn't a root. *)
val with_toplevel : t -> Value.t Ident.Id_table.t -> t

val toplevel : t -> Value.t Ident.Id_table.t
val directory : t -> File_path.Absolute.t
val store : t -> Store.t

(** [t] with a frame of [values] added *)
val bind : t -> Value.t iarray -> t

(** [t] with a frame of one value added *)
val bind1 : t -> Value.t -> t

(** Slot [index] of the frame [depth] frames out *)
val lookup : t -> depth:int -> index:int -> Value.t

(** Look up [ident] in the attrsets of the [with]s in the frames at [withs], innermost
    first, forcing them as necessary. Raises an undefined variable error at [loc] if none
    of them has it. *)
val find_with
  :  Parallel.t @ local
  -> t
  -> loc:Location.t
  -> ident:Ident.t
  -> withs:int iarray
  -> Value.t
