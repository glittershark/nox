open! Core

type t = Types.origin =
  | Unknown
  | Same of Location.t
  | Literal of Ast.static_binding iarray
  | Formals of Ast.formals
  | Located of
      { locations : Location.t Ident.Map.t
      ; rest : t
      }
  | Update of
      { left : t
      ; right : Types.attrs
      ; size : int
      }

let rec find_static (static : Ast.static_binding iarray) ident ~lo ~hi
  : Location.t or_null
  =
  if lo >= hi
  then Null
  else (
    let mid = (lo + hi) / 2 in
    let { Ast.name; loc; value = _ } = Iarray.get static mid in
    let c = Ident.compare ident name in
    if c = 0
    then This loc
    else if c < 0
    then find_static static ident ~lo ~hi:mid
    else find_static static ident ~lo:(mid + 1) ~hi)
;;

let rec find t ident : Location.t or_null =
  match t with
  | Unknown -> Null
  | Same loc -> This loc
  | Literal static -> find_static static ident ~lo:0 ~hi:(Iarray.length static)
  | Formals { formals; ellipsis = _; as_ = _ } ->
    Iarray.find_map_or_null formals ~f:(fun { name; loc; default = _ } ->
      if Ident.equal name ident then This loc else Null)
  | Located { locations; rest } ->
    (match Map.find_or_null locations ident with
     | This loc -> This loc
     | Null -> find rest ident)
  | Update { left; right; size = _ } ->
    if Map.mem right.#attrs ident then find right.#origin ident else find left ident
;;

let rec size = function
  | Unknown | Same _ | Literal _ | Formals _ -> 0
  | Located { locations = _; rest } -> size rest
  | Update { size; _ } -> size
;;

(* [acc] with the location of each of [names]. Each [Update] only takes time in proportion
   to the smaller of [names] and its right side, so this can be used for a few names from
   an origin that has many. *)
let rec add_locations t (names : Types.value Ident.Map.t) acc =
  if Map.is_empty names
  then acc
  else (
    match t with
    | Unknown -> acc
    | Update { left; right; size = _ } ->
      let from_right =
        Map.merge_by_case names right.#attrs ~first:Drop ~second:Drop ~both:Keep_first
      in
      let from_left =
        if Map.is_empty from_right
        then names
        else Map.merge_by_case names from_right ~first:Keep ~second:Drop ~both:Drop
      in
      add_locations left from_left (add_locations right.#origin from_right acc)
    | Same _ | Literal _ | Formals _ | Located _ ->
      Map.fold names ~init:acc ~f:(fun ~key ~data:_ acc ->
        match find t key with
        | Null -> acc
        | This loc -> Map.set acc ~key ~data:loc))
;;

(* [Update]s of up to this size are always kept. Most attrsets are small, and looking up
   their locations more often than this is slow: with a limit of 32, evaluating nixpkgs'
   [hello] took about 15% longer. *)
let min_max_size = 128

let update ~(left : Types.attrs) ~(right : Types.attrs) result =
  match left.#origin, right.#origin with
  | Unknown, Unknown -> Unknown
  | _ when Map.is_empty right.#attrs -> left.#origin
  (* Every attribute is from [right] *)
  | _ when Map.length right.#attrs = Map.length result -> right.#origin
  | left_origin, right_origin ->
    (* [right]'s origin mostly retains attributes that are also in [right], so they aren't
       both counted *)
    let size = size left_origin + Int.max (Map.length right.#attrs) (size right_origin) in
    let t = Update { left = left_origin; right; size } in
    if size <= Int.max min_max_size (2 * Map.length result)
    then t
    else (
      let locations = add_locations t result (Map.empty (module Ident)) in
      if Map.is_empty locations then Unknown else Located { locations; rest = Unknown })
;;
