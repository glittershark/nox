open! Core
open Await_kernel
open! Ox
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
   means that another domain is waiting for the result, so it must be woken up.

   An uncomputed thunk's state is its function itself, rather than a block pointing to it,
   which saves allocating that block for every thunk. A function is a block with a closure
   (or infix) tag, which none of [state]'s constructors have, so [is_uncomputed] tells
   them apart.

   The awaitable holds a [repr], which is either a [state] or a function. It mustn't have
   type [state]: the compiler would then assume that it can't be a function, and treat
   calling it as unreachable. A [repr] is only converted to a [state] or a function once
   [is_uncomputed] has said which it is. *)
type ('a : value_or_null) state =
  | Computing
  | Awaiters
  | Computed of 'a @@ contended portable
  | Deeply_forced of 'a @@ contended portable
  | Error of exn

type repr : value mod contended portable
type ('a : value_or_null) t = repr Awaitable.t

external repr_of_state
  : ('a : value_or_null).
  'a state @ contended portable -> repr
  @@ portable
  = "%identity"

external state_of_repr
  : ('a : value_or_null).
  repr -> 'a state @ contended portable
  @@ portable
  = "%identity"

(* The function in an uncomputed thunk is called at most once, since only the domain whose
   compare-and-set replaces it with [Computing] calls it. The type system can't see that,
   so [once] is asserted away, as [Await_sync.Lazy] does. *)
external repr_of_fun
  : ('a : value_or_null).
  (Parallel.t @ local -> 'a @ contended portable) @ once portable -> repr
  @@ portable
  = "%identity"

external fun_of_repr
  : ('a : value_or_null).
  repr -> (Parallel.t @ local -> 'a @ contended portable) @ portable
  @@ portable
  = "%identity"

external obj_of_repr : repr @ local -> Obj.t @ contended local @@ portable = "%identity"

(* The tag in the header of the block [obj], which is the word before it *)
let[@inline] tag (obj : Obj.t @ contended local) =
  let header =
    Ptr.Imm.unsafe_get
      ((Ptr.Imm.advance [@kind bits64] [@mode local])
         ((Ptr.Imm.reinterpret_value [@mode local]) (Obj.magic_uncontended obj)
          : i64 Ptr.Imm.t)
         ~by:I64.minus_one)
  in
  I64.to_int_trunc I64.O.(header land #0xFFL)
;;

let[@inline] is_uncomputed repr =
  let obj = obj_of_repr repr in
  Obj.is_block obj && tag obj >= Obj.closure_tag
;;

let computing = repr_of_state Computing
let awaiters = repr_of_state Awaiters
let from_fun f = Awaitable.make (repr_of_fun f)
let from_val v = Awaitable.make (repr_of_state (Computed v))

let peek t =
  let repr = Awaitable.get t in
  if is_uncomputed repr
  then Null
  else (
    match state_of_repr repr with
    | Computed v | Deeply_forced v -> This v
    | Computing | Awaiters | Error _ -> Null)
;;

let rec force par t =
  let repr = Awaitable.get t in
  if is_uncomputed repr
  then (
    match Awaitable.compare_and_set t ~if_phys_equal_to:repr ~replace_with:computing with
    | Compare_failed -> force par t
    | Set_here ->
      let computed =
        try Computed ((fun_of_repr repr) par) with
        | exn -> Error exn
      in
      (* Only this domain replaces [Computing], so the state was that or [Awaiters] *)
      if phys_equal (Awaitable.exchange t (repr_of_state computed)) awaiters
      then Awaitable.broadcast t;
      (match computed with
       | Computed v -> v
       | Error exn -> raise exn
       | Computing | Awaiters | Deeply_forced _ -> assert false))
  else (
    match state_of_repr repr with
    | Computed v | Deeply_forced v -> v
    | Error exn -> raise exn
    | Computing ->
      (* Tell the domain computing it that someone's waiting *)
      (match
         Awaitable.compare_and_set t ~if_phys_equal_to:computing ~replace_with:awaiters
       with
       | Compare_failed -> force par t
       | Set_here -> wait par t)
    | Awaiters -> wait par t)

(* Blocks until [t] is no longer [Awaiters], in the same way as [Parallel.Lazy.force] *)
and wait par t =
  let w =
    (Await.Expert.create [@alloc stack])
      ~sync:(Parallel.sync par)
      ~terminator:Terminator.unkillable
  in
  match Awaitable.await w t ~until_phys_unequal_to:awaiters with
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
  let repr = Awaitable.get t in
  let deeply_forced =
    (not (is_uncomputed repr))
    &&
    match state_of_repr repr with
    | Deeply_forced _ -> true
    | Computing | Awaiters | Computed _ | Error _ -> false
  in
  if deeply_forced
  then Deep_force.forced
  else (
    match ancestor_depth ancestors t ~depth:(depth - 1) with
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
        (* [t] has been forced, so its state isn't uncomputed *)
        let repr = Awaitable.get t in
        (match state_of_repr repr with
         | Computed v ->
           (* If this fails, another domain marked it first *)
           ignore
             (Awaitable.compare_and_set
                t
                ~if_phys_equal_to:repr
                ~replace_with:(repr_of_state (Deeply_forced v))
              : Awaitable.Compare_failed_or_set_here.t)
         | Computing | Awaiters | Deeply_forced _ | Error _ -> ());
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
