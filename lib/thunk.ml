open! Core
open Await_kernel
module Awaitable = Await_sync.Await.Awaitable

(* The same state machine as [Await_sync.Lazy]:

   {v
     [from_val]------------------------------------+--> Computed
                                                   |
     [from_fun] -> Uncomputed --[force]--> Computing --+--> Error
                                   |               |
                                   +--> Awaiters --+
   v}

   [Computed] and [Error] are terminal. [Awaiters] means that another domain is waiting
   for the result, so it must be woken up. *)
type ('a : value_or_null) state =
  | Uncomputed of (Parallel.t @ local -> 'a @ contended portable) @@ portable
  | Computing
  | Awaiters
  | Computed of 'a @@ contended portable
  | Error of exn

type ('a : value_or_null) t = 'a state Awaitable.t

(* The function in an [Uncomputed] thunk is called at most once, since only the domain
   whose compare-and-set replaces [Uncomputed] with [Computing] calls it. The type system
   can't see that, so [once] is asserted away, as [Await_sync.Lazy] does. *)
external magic_many
  : ('a : value_or_null).
  'a @ once portable -> 'a @ many portable
  @@ portable
  = "%identity"

let from_fun f = Awaitable.make (Uncomputed (magic_many f))
let from_val v = Awaitable.make (Computed v)

let peek t =
  match Awaitable.get t with
  | Computed v -> This v
  | Uncomputed _ | Computing | Awaiters | Error _ -> Null
;;

let rec force par t =
  match Awaitable.get t with
  | Computed v -> v
  | Error exn -> raise exn
  | Uncomputed f as prev ->
    (match Awaitable.compare_and_set t ~if_phys_equal_to:prev ~replace_with:Computing with
     | Compare_failed -> force par t
     | Set_here ->
       let computed =
         try Computed (f par) with
         | exn -> Error exn
       in
       (match Awaitable.exchange t computed with
        | Awaiters -> Awaitable.broadcast t
        | Uncomputed _ | Computing | Computed _ | Error _ -> ());
       (match computed with
        | Computed v -> v
        | Error exn -> raise exn
        | Uncomputed _ | Computing | Awaiters -> assert false))
  | Computing ->
    (* Tell the domain computing it that someone's waiting *)
    (match
       Awaitable.compare_and_set t ~if_phys_equal_to:Computing ~replace_with:Awaiters
     with
     | Compare_failed -> force par t
     | Set_here -> wait par t)
  | Awaiters -> wait par t

(* Blocks until [t] is no longer [Awaiters], in the same way as [Parallel.Lazy.force] *)
and wait par t =
  let w =
    (Await.Expert.create [@alloc stack])
      ~sync:(Parallel.sync par)
      ~terminator:Terminator.unkillable
  in
  match Awaitable.await w t ~until_phys_unequal_to:Awaiters with
  | Signaled -> force par t
  | Terminated -> raise Await.Terminated
;;

let sexp_of_t sexp_of_a t =
  match peek t with
  | Null -> [%sexp "<thunk>"]
  | This v -> sexp_of_a v
;;

[%%template
[@@@mode.default p = (portable, nonportable)]

let quickcheck_generator (type a : value mod contended portable) a =
  (Quickcheck.Generator.map [@mode p]) ~f:(fun (a : a) -> from_val a) a
;;

let quickcheck_observer (type a : value mod contended portable) a =
  (Quickcheck.Observer.unmap [@mode p]) ~f:(fun t : a -> force Parallel.sequential t) a
;;

let quickcheck_shrinker (type a : value mod contended portable) a =
  (Quickcheck.Shrinker.map [@mode p])
    a
    ~f:(fun (a : a) -> from_val a)
    ~f_inverse:(fun t : a -> force Parallel.sequential t)
;;]
