open! Core
open! Import

module Element = struct
  (* The order of the constructors matters: it's the order of [NixStringContextElem]'s
     variants, which decides which element is named in errors *)
  type t =
    | Opaque of { path : Store_path.t }
    | Drv_deep of { drv_path : Store_path.t }
    | Built of
        { drv_path : Store_path.t
        ; output : string
        }
  [@@deriving compare, equal, sexp_of, quickcheck ~portable]

  let to_string = function
    | Opaque { path } -> Store_path.to_string path
    | Drv_deep { drv_path } -> "=" ^ Store_path.to_string drv_path
    | Built { drv_path; output } -> [%string "!%{output}!%{drv_path#Store_path}"]
  ;;

  let path = function
    | Opaque { path } -> path
    | Drv_deep { drv_path } | Built { drv_path; output = _ } -> drv_path
  ;;
end

(* Sorted, without duplicates, and never empty. Contexts are usually small, so merging
   arrays is cheaper than a tree. *)
type t = Element.t iarray [@@deriving equal, sexp_of]

let quickcheck_generator =
  (Nonempty_list.quickcheck_generator [@mode portable]) Element.quickcheck_generator
  |> (Quickcheck.Generator.map [@mode portable]) ~f:Nonempty_list.to_iarray
;;

let quickcheck_shrinker =
  (Iarray.quickcheck_shrinker [@mode portable]) Element.quickcheck_shrinker
  |> (Quickcheck.Shrinker.filter [@mode portable]) ~f:(fun iarr ->
    not (Iarray.is_empty iarr))
;;

let quickcheck_observer =
  (Iarray.quickcheck_observer [@mode portable]) Element.quickcheck_observer
;;

let of_list elements : t or_null =
  match elements with
  | [] -> Null
  | _ :: _ ->
    This (List.dedup_and_sort elements ~compare:Element.compare |> Iarray.of_list)
;;

let elements t = t
let first t = Iarray.get t 0

(* Elements are usually shared between contexts, so check that first, which skips
   comparing strings *)
let compare_elements e1 e2 = if phys_equal e1 e2 then 0 else Element.compare e1 e2

(* The length of the union of [t1] and [t2] *)
let[@zero_alloc] union_length t1 t2 =
  let len1 = Iarray.length t1 in
  let len2 = Iarray.length t2 in
  let[@inline] rec go i j n =
    if i >= len1
    then n + (len2 - j)
    else if j >= len2
    then n + (len1 - i)
    else (
      match compare_elements (Iarray.unsafe_get t1 i) (Iarray.unsafe_get t2 j) with
      | 0 -> go (i + 1) (j + 1) (n + 1)
      | c when c < 0 -> go (i + 1) j (n + 1)
      | _ -> go i (j + 1) (n + 1))
  in
  go 0 0 0
;;

let union t1 t2 =
  if phys_equal t1 t2
  then t1
  else (
    let len1 = Iarray.length t1 in
    let len2 = Iarray.length t2 in
    let n = union_length t1 t2 in
    if n = len1
    then t1
    else if n = len2
    then t2
    else (
      let result = Array.create ~len:n (Iarray.unsafe_get t1 0) in
      let copy_rest t ~from ~to_ =
        for offset = 0 to Iarray.length t - from - 1 do
          Array.unsafe_set result (to_ + offset) (Iarray.unsafe_get t (from + offset))
        done
      in
      let[@inline] rec fill i j k =
        if i >= len1
        then copy_rest t2 ~from:j ~to_:k
        else if j >= len2
        then copy_rest t1 ~from:i ~to_:k
        else (
          let e1 = Iarray.unsafe_get t1 i in
          let e2 = Iarray.unsafe_get t2 j in
          match compare_elements e1 e2 with
          | 0 ->
            Array.unsafe_set result k e1;
            fill (i + 1) (j + 1) (k + 1)
          | c when c < 0 ->
            Array.unsafe_set result k e1;
            fill (i + 1) j (k + 1)
          | _ ->
            Array.unsafe_set result k e2;
            fill i (j + 1) (k + 1))
      in
      fill 0 0 0;
      Iarray.unsafe_of_array__promise_no_mutation result))
;;

let union_or_null t1 t2 =
  match #(t1, t2) with
  | #(Null, t) | #(t, Null) -> t
  | #(This t1, This t2) -> This (union t1 t2)
;;

module By_path = struct
  type t =
    { path : Store_path.t
    ; opaque : bool
    ; drv_deep : bool
    ; outputs : string iarray
    }
end

(* Elements are sorted by kind, then path, so each kind's paths are in order, and a
   derivation's [Built] outputs are together. Merges the three kinds' paths. *)
let by_path t : By_path.t iarray =
  let n = Iarray.length t in
  let rec first_not ~f i =
    if i < n && f (Iarray.unsafe_get t i) then first_not ~f (i + 1) else i
  in
  let drv_deep_start =
    first_not 0 ~f:(function
      | Element.Opaque _ -> true
      | Drv_deep _ | Built _ -> false)
  in
  let built_start =
    first_not drv_deep_start ~f:(function
      | Element.Drv_deep _ -> true
      | Opaque _ | Built _ -> false)
  in
  let opaque_path i =
    match Iarray.unsafe_get t i with
    | Opaque { path } -> path
    | Drv_deep _ | Built _ -> assert false
  in
  let drv_deep_path i =
    match Iarray.unsafe_get t i with
    | Drv_deep { drv_path } -> drv_path
    | Opaque _ | Built _ -> assert false
  in
  let built i =
    match Iarray.unsafe_get t i with
    | Built { drv_path; output } -> #(drv_path, output)
    | Opaque _ | Drv_deep _ -> assert false
  in
  let built_path i =
    let #(drv_path, _) = built i in
    drv_path
  in
  (* There are at most as many paths as elements. Filled with a path that's replaced. *)
  let result =
    Array.create
      ~len:n
      { By_path.path = Element.path (first t)
      ; opaque = false
      ; drv_deep = false
      ; outputs = [::]
      }
  in
  let min_path p1 p2 =
    match p1 with
    | Null -> This p2
    | This p1 -> This (if Store_path.compare p1 p2 <= 0 then p1 else p2)
  in
  let rec go i j k count =
    let path = Null in
    let path = if i < drv_deep_start then min_path path (opaque_path i) else path in
    let path = if j < built_start then min_path path (drv_deep_path j) else path in
    let path = if k < n then min_path path (built_path k) else path in
    match path with
    | Null -> count
    | This path ->
      let opaque = i < drv_deep_start && Store_path.equal (opaque_path i) path in
      let drv_deep = j < built_start && Store_path.equal (drv_deep_path j) path in
      let outputs_end =
        first_not k ~f:(function
          | Built { drv_path; output = _ } -> Store_path.equal drv_path path
          | Opaque _ | Drv_deep _ -> false)
      in
      let outputs =
        Iarray.init (outputs_end - k) ~f:(fun o ->
          let #(_, output) = built (k + o) in
          output)
      in
      Array.unsafe_set result count { By_path.path; opaque; drv_deep; outputs };
      go
        (if opaque then i + 1 else i)
        (if drv_deep then j + 1 else j)
        outputs_end
        (count + 1)
  in
  let count = go 0 drv_deep_start built_start 0 in
  if count = n
  then Iarray.unsafe_of_array__promise_no_mutation result
  else Iarray.unsafe_of_array__promise_no_mutation (Array.sub result ~pos:0 ~len:count)
;;

(* Whether [a] is strictly increasing, so sorted without duplicates *)
let is_strictly_increasing a ~compare =
  let rec go i =
    i >= Iarray.length a
    || (compare (Iarray.unsafe_get a (i - 1)) (Iarray.unsafe_get a i) < 0 && go (i + 1))
  in
  go 1
;;

(* Sorts [a] and removes duplicates, in a copy *)
let sort_and_dedup a ~compare =
  let a = Iarray.to_array a in
  Array.sort a ~compare;
  (* Moves each element that differs from the last one kept to after it *)
  let len =
    Array.foldi a ~init:0 ~f:(fun i len x ->
      if i > 0 && compare x (Array.unsafe_get a (len - 1)) = 0
      then len
      else (
        Array.unsafe_set a len x;
        len + 1))
  in
  Iarray.unsafe_of_array__promise_no_mutation
    (if len = Array.length a then a else Array.sub a ~pos:0 ~len)
;;

let of_by_path (paths : By_path.t iarray) : t or_null =
  (* Outputs are often listed out of order, like [\[ "out" "dev" \]], so sort just those *)
  let paths =
    if Iarray.for_all paths ~f:(fun (p : By_path.t) ->
         is_strictly_increasing p.outputs ~compare:String.compare)
    then paths
    else
      Iarray.map paths ~f:(fun (p : By_path.t) ->
        if is_strictly_increasing p.outputs ~compare:String.compare
        then p
        else { p with outputs = sort_and_dedup p.outputs ~compare:String.compare })
  in
  let is_in_order =
    is_strictly_increasing paths ~compare:(fun (p1 : By_path.t) (p2 : By_path.t) ->
      Store_path.compare p1.path p2.path)
  in
  if not is_in_order
  then
    (* Not sorted already, such as if paths were canonicalized, so this is rare *)
    Iarray.to_list paths
    |> List.concat_map ~f:(fun ({ path; opaque; drv_deep; outputs } : By_path.t) ->
      (if opaque then [ Element.Opaque { path } ] else [])
      @ (if drv_deep then [ Element.Drv_deep { drv_path = path } ] else [])
      @ List.map (Iarray.to_list outputs) ~f:(fun output ->
        Element.Built { drv_path = path; output }))
    |> of_list
  else (
    (* The elements in order: each kind's, for paths in order *)
    let count =
      Iarray.fold
        paths
        ~init:0
        ~f:(fun count ({ path = _; opaque; drv_deep; outputs } : By_path.t) ->
          count + Bool.to_int opaque + Bool.to_int drv_deep + Iarray.length outputs)
    in
    if count = 0
    then Null
    else (
      (* Filled with an element that's replaced *)
      let result =
        Array.create ~len:count (Element.Opaque { path = (Iarray.get paths 0).path })
      in
      let k =
        Iarray.fold paths ~init:0 ~f:(fun k (p : By_path.t) ->
          if p.opaque
          then (
            Array.unsafe_set result k (Element.Opaque { path = p.path });
            k + 1)
          else k)
      in
      let k =
        Iarray.fold paths ~init:k ~f:(fun k (p : By_path.t) ->
          if p.drv_deep
          then (
            Array.unsafe_set result k (Element.Drv_deep { drv_path = p.path });
            k + 1)
          else k)
      in
      let (_ : int) =
        Iarray.fold paths ~init:k ~f:(fun k (p : By_path.t) ->
          Iarray.fold p.outputs ~init:k ~f:(fun k output ->
            Array.unsafe_set result k (Element.Built { drv_path = p.path; output });
            k + 1))
      in
      This (Iarray.unsafe_of_array__promise_no_mutation result)))
;;
