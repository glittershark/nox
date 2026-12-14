@@ portable

open! Core

(** A deferred computation that can be shared between domains, like [Parallel.Lazy.t].

    The state of a thunk is a [repr] that its owner keeps in a [mutable _ [@atomic]]
    record field, and passes to these functions with [[%atomic.loc]]. *)

[@@@implicit_kind: ('a : value_or_null)]

type 'a repr : value mod contended portable

val uncomputed
  :  (Parallel.t @ local -> 'a @ contended portable) @ global once portable
  -> 'a repr

(** The state of an already computed thunk *)
val computed : 'a @ contended portable -> 'a repr

(** The value of the thunk at [loc], computing it if no domain has yet. If another domain
    is computing it, this blocks until it's done. If computing it raised, this raises the
    same exception. *)
val force : Parallel.t @ local -> 'a repr Atomic.Loc.t @ local -> 'a @ contended portable

(** The thunk's value, if it has been computed *)
val peek : ('v : value). 'v repr -> 'v or_null @ contended portable

(** The result of deep forcing part of a value, which [deep_force]'s [children] combines
    for the parts of a value *)
module Deep_force : sig
  type t : immediate

  (** The result for a part of a value with no thunks in it *)
  val forced : t

  val combine : t -> t -> t
end

(** Force every thunk reachable from [v]. [children par ctx v ~force] must call [force] on
    each thunk directly inside [v], and return the [combine]d results, or [forced] if
    there are none. A thunk is given as the value that holds its state, at [loc thunk],
    which is also what tells thunks apart. [ctx] is passed through to [children] for the
    thunks' values, for example to limit how deep the value is.

    This terminates on cyclic values. A thunk whose value has been deep forced is skipped
    from then on, unless forcing it raised. *)
val deep_force
  :  Parallel.t @ local
  -> 'ctx
  -> 'a @ contended portable
  -> children:
       (Parallel.t @ local
        -> 'ctx
        -> 'a @ contended portable
        -> force:(Parallel.t @ local -> 'ctx -> 'a @ contended portable -> Deep_force.t)
           @ portable
        -> Deep_force.t)
     @ portable
  -> loc:('a @ contended portable -> 'a repr Atomic.Loc.t @ local) @ portable
  -> unit

(** The value if it has been computed, or [<thunk>] *)
val sexp_of_repr : ('v : value mod contended). ('v -> Sexp.t) -> 'v repr -> Sexp.t
