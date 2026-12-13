@@ portable

open! Core

(** A deferred computation that can be shared between domains, like [Parallel.Lazy.t].

    [Parallel.Lazy.from_fun] wraps the function in two more closures before storing it.
    This stores the function itself, which matters because every Nix thunk is one of
    these, and they're most of what survives to the major heap. *)

[@@@implicit_kind: ('a : value_or_null)]

type 'a t : value mod contended non_float portable

(** A thunk that computes [f par] when it's first forced, with the [par] passed to
    {!force} *)
val from_fun
  :  (Parallel.t @ local -> 'a @ contended portable) @ global once portable
  -> 'a t

(** An already computed thunk *)
val from_val : 'a @ contended portable -> 'a t

(** The thunk's value, computing it if no domain has yet. If another domain is computing
    it, this blocks until it's done. If computing it raised, this raises the same
    exception. *)
val force : Parallel.t @ local -> 'a t -> 'a @ contended portable

(** The thunk's value, if it has been computed *)
val peek : ('v : value). 'v t -> 'v or_null @ contended portable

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
    there are none. [ctx] is passed through to [children] for the thunks' values, for
    example to limit how deep the value is.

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
        -> force:(Parallel.t @ local -> 'ctx -> 'a t -> Deep_force.t) @ portable
        -> Deep_force.t)
     @ portable
  -> unit

(** The value if it has been computed, or [<thunk>] *)
val sexp_of_t : ('v : value mod contended). ('v -> Sexp.t) -> 'v t -> Sexp.t

(* Generated thunks are already computed *)
[%%rederive:
  type nonrec ('v : value mod contended portable) t = 'v t
  [@@deriving quickcheck ~portable]]
