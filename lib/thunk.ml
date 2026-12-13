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

   [Computed] and [Error] are terminal, except that [deep_force] replaces [Computed] with
   [Deeply_forced] once everything reachable from the value has been forced. [Awaiters]
   means that another domain is waiting for the result, so it must be woken up. *)
type ('a : value_or_null) state =
  | Uncomputed of (Parallel.t @ local -> 'a @ contended portable) @@ portable
  | Computing
  | Awaiters
  | Computed of 'a @@ contended portable
  | Deeply_forced of 'a @@ contended portable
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
  | Computed v | Deeply_forced v -> This v
  | Uncomputed _ | Computing | Awaiters | Error _ -> Null
;;

let rec force par t =
  match Awaitable.get t with
  | Computed v | Deeply_forced v -> v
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
        | Uncomputed _ | Computing | Computed _ | Deeply_forced _ | Error _ -> ());
       (match computed with
        | Computed v -> v
        | Error exn -> raise exn
        | Uncomputed _ | Computing | Awaiters | Deeply_forced _ -> assert false))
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

module Deep_force = struct
  (* The depth of the shallowest thunk still being forced by [deep_force] that was reached
     again, through a cycle, or [Int.max_value] *)
  type t = int

  let forced = Int.max_value
  let combine = Int.min
end

(* The depth of [t] in [ancestors], the thunks being forced above it, where the last one
   has depth 0 *)
let rec ancestor_depth ancestors t ~depth : int or_null =
  match ancestors with
  | [] -> Null
  | ancestor :: ancestors ->
    if phys_equal ancestor t
    then This depth
    else ancestor_depth ancestors t ~depth:(depth - 1)
;;

(* [t] is marked as [Deeply_forced], so that it's skipped from then on, once everything
   reachable from it has been forced. That's only known if nothing below it reached one of
   its own ancestors: they're still being forced, and might yet raise, and then [t] would
   reach the error too. *)
let rec deep_force_thunk (par : Parallel.t @ local) ctx t ~ancestors ~depth ~children
  : Deep_force.t
  =
  match Awaitable.get t with
  | Deeply_forced _ -> Deep_force.forced
  | Uncomputed _ | Computing | Awaiters | Computed _ | Error _ ->
    (match ancestor_depth ancestors t ~depth:(depth - 1) with
     | This depth -> depth
     | Null ->
       let reached =
         children par ctx (force par t) ~force:(fun par ctx child ->
           deep_force_thunk
             par
             ctx
             child
             ~ancestors:(t :: ancestors)
             ~depth:(depth + 1)
             ~children)
       in
       if reached >= depth
       then (
         (match Awaitable.get t with
          | Computed v as prev ->
            (* If this fails, another domain marked it first *)
            ignore
              (Awaitable.compare_and_set
                 t
                 ~if_phys_equal_to:prev
                 ~replace_with:(Deeply_forced v)
               : Awaitable.Compare_failed_or_set_here.t)
          | Uncomputed _ | Computing | Awaiters | Deeply_forced _ | Error _ -> ());
         Deep_force.forced)
       else reached)
;;

let deep_force (par : Parallel.t @ local) ctx v ~children =
  ignore
    (children par ctx v ~force:(fun par ctx t ->
       deep_force_thunk par ctx t ~ancestors:[] ~depth:0 ~children)
     : Deep_force.t)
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
