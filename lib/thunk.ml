open! Core
open Await_kernel
open! Ox
module Ivar = Await_sync.Await.Ivar

(* A thunk is a [repr Atomic.Loc.t] containing a lazy value.

   It has the same states as [Await_sync.Lazy], represented as [repr]

   {v
     [computed] -------------------------------------+--> Computed
                                                     |
     [uncomputed] -> Uncomputed --[force]--> Computing --+--> Error
                                     |               |
                                     +--> Waiting ---+
   v}

   [Computed] and [Error] are terminal, except that [deep_force] replaces [Computed] with
   [Deeply_forced] once everything reachable from the value has been forced. [Waiting]
   means that other domains are waiting for the result in its ivar, which the domain
   computing it fills. It's only allocated when that happens, which is rare.

   An uncomputed thunk's state is its function itself, rather than a block pointing to it,
   which saves allocating that block for every thunk. A function is a block with a closure
   (or infix) tag, which none of [state]'s constructors have, so [is_uncomputed] tells
   them apart.

   The location holds a [repr], which is either a [state] or a function. It mustn't have
   type [state]: the compiler would then assume that it can't be a function, and treat
   calling it as unreachable. A [repr] is only converted to a [state] or a function once
   [is_uncomputed] has said which it is. *)
type ('a : value_or_null) state =
  | Computing
  | Waiting of 'a state Ivar.t (** Filled with [Computed] or [Error] *)
  | Computed of 'a @@ contended portable
  | Deeply_forced of 'a @@ contended portable
  | Error of exn

type ('a : value_or_null) repr : value mod contended portable

external repr_of_state
  : ('a : value_or_null).
  'a state @ contended portable -> 'a repr
  @@ portable
  = "%identity"

external state_of_repr
  : ('a : value_or_null).
  'a repr -> 'a state @ contended portable
  @@ portable
  = "%identity"

(* The function in an uncomputed thunk is called at most once, since only the domain whose
   compare-and-set replaces it with [Computing] calls it. The type system can't see that,
   so [once] is asserted away, as [Await_sync.Lazy] does. *)
external repr_of_fun
  : ('a : value_or_null).
  (Parallel.t @ local -> 'a @ contended portable) @ once portable -> 'a repr
  @@ portable
  = "%identity"

external fun_of_repr
  : ('a : value_or_null).
  'a repr -> (Parallel.t @ local -> 'a @ contended portable) @ portable
  @@ portable
  = "%identity"

external obj_of_repr
  : ('a : value_or_null).
  'a repr @ local -> Obj.t @ contended local
  @@ portable
  = "%identity"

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

let uncomputed f = repr_of_fun f
let computed v = repr_of_state (Computed v)

let peek repr =
  if is_uncomputed repr
  then Null
  else (
    match state_of_repr repr with
    | Computed v | Deeply_forced v -> This v
    | Computing | Waiting _ | Error _ -> Null)
;;

let[@inline] result
  : ('a : value_or_null). 'a state @ contended portable -> 'a @ contended portable
  = function
  | Computed v | Deeply_forced v -> v
  | Error exn -> raise exn
  | Computing | Waiting _ -> assert false
;;

let rec force par (loc : _ repr Atomic.Loc.t @ local) =
  let repr = Atomic.Loc.get loc in
  if is_uncomputed repr
  then (
    match
      Atomic.Loc.compare_and_set
        loc
        ~if_phys_equal_to:repr
        ~replace_with:(repr_of_state Computing)
    with
    | Compare_failed -> force par loc
    | Set_here ->
      let computed =
        try Computed ((fun_of_repr repr) par) with
        | exn -> Error exn
      in
      (* Only this domain replaces [Computing], and others only replace it with [Waiting],
         so the state was one of those *)
      (match state_of_repr (Atomic.Loc.exchange loc (repr_of_state computed)) with
       | Waiting ivar -> Ivar.fill_exn ivar computed
       | Computing | Computed _ | Deeply_forced _ | Error _ -> ());
      result computed)
  else (
    match state_of_repr repr with
    | Computed v | Deeply_forced v -> v
    | Error exn -> raise exn
    | Computing ->
      (* Tell the domain computing it where to put the result *)
      let ivar = Ivar.create () in
      (match
         Atomic.Loc.compare_and_set
           loc
           ~if_phys_equal_to:repr
           ~replace_with:(repr_of_state (Waiting ivar))
       with
       | Set_here -> wait par ivar
       | Compare_failed -> force par loc)
    | Waiting ivar -> wait par ivar)

(* Blocks until [ivar] is filled, in the same way as [Parallel.Lazy.force] *)
and wait par ivar =
  let w =
    (Await.Expert.create [@alloc stack])
      ~sync:(Parallel.sync par)
      ~terminator:Terminator.unkillable
  in
  result (Ivar.read w ivar)
;;

module Deep_force = struct
  (* The depth of the shallowest thunk still being forced by [deep_force] that was reached
     again, through a cycle, or [Int.max_value] *)
  type t = int

  let forced = Int.max_value
  let combine = Int.min
end

(* The depth of [v] in [ancestors], the thunks being forced above it, where the last one
   has depth 0 *)
let rec ancestor_depth ancestors v ~depth : int or_null =
  match ancestors with
  | [] -> Null
  | ancestor :: ancestors ->
    if phys_equal ancestor v
    then This depth
    else ancestor_depth ancestors v ~depth:(depth - 1)
;;

(* [v]'s thunk is marked as [Deeply_forced], so that it's skipped from then on, once
   everything reachable from it has been forced. That's only known if nothing below it
   reached one of its own ancestors: they're still being forced, and might yet raise, and
   then [v] would reach the error too. *)
let rec deep_force_thunk
  : 'ctx ('a : value_or_null).
  Parallel.t @ local
  -> 'ctx
  -> 'a @ contended portable
  -> ancestors:'a list @ contended portable
  -> depth:int
  -> children:
       (Parallel.t @ local
        -> 'ctx
        -> 'a @ contended portable
        -> force:(Parallel.t @ local -> 'ctx -> 'a @ contended portable -> Deep_force.t)
           @ portable
        -> Deep_force.t)
     @ portable
  -> loc:('a @ contended portable -> 'a repr Atomic.Loc.t @ local) @ portable
  -> Deep_force.t
  =
  fun par ctx v ~ancestors ~depth ~children ~loc ->
  let repr = Atomic.Loc.get (loc v) in
  let deeply_forced =
    (not (is_uncomputed repr))
    &&
    match state_of_repr repr with
    | Deeply_forced _ -> true
    | Computing | Waiting _ | Computed _ | Error _ -> false
  in
  if deeply_forced
  then Deep_force.forced
  else (
    match ancestor_depth ancestors v ~depth:(depth - 1) with
    | This depth -> depth
    | Null ->
      let reached =
        children
          par
          ctx
          (force par (loc v))
          ~force:(fun par ctx child ->
            deep_force_thunk
              par
              ctx
              child
              ~ancestors:(v :: ancestors)
              ~depth:(depth + 1)
              ~children
              ~loc)
      in
      if reached >= depth
      then (
        (* [v] has been forced, so its state isn't uncomputed *)
        let repr = Atomic.Loc.get (loc v) in
        (match state_of_repr repr with
         | Computed forced ->
           (* If this fails, another domain marked it first *)
           ignore
             (Atomic.Loc.compare_and_set
                (loc v)
                ~if_phys_equal_to:repr
                ~replace_with:(repr_of_state (Deeply_forced forced))
              : Atomic.Compare_failed_or_set_here.t)
         | Computing | Waiting _ | Deeply_forced _ | Error _ -> ());
        Deep_force.forced)
      else reached)
;;

let deep_force (par : Parallel.t @ local) ctx v ~children ~loc =
  ignore
    (children par ctx v ~force:(fun par ctx v ->
       deep_force_thunk par ctx v ~ancestors:[] ~depth:0 ~children ~loc)
     : Deep_force.t)
;;

let sexp_of_repr sexp_of_a repr =
  match peek repr with
  | Null -> [%sexp "<thunk>"]
  | This v -> sexp_of_a v
;;
