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

(** The value if it has been computed, or [<thunk>] *)
val sexp_of_t : ('v : value mod contended). ('v -> Sexp.t) -> 'v t -> Sexp.t

(* Generated thunks are already computed *)
[%%rederive:
  type nonrec ('v : value mod contended portable) t = 'v t
  [@@deriving quickcheck ~portable]]
