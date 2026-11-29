open! Core
open! Import

type t =
  | Empty
  | Let of
      { bindings : Value.t Ident.Map.t
      ; next : t
      }
  | With_ of
      { attrs : Value.t
      ; next : t
      }

let empty = Empty

let set t ~ident ~value =
  match t with
  | Empty | With_ _ -> Let { bindings = Ident.Map.singleton ident value; next = t }
  | Let { bindings; next } ->
    Let { bindings = Map.set bindings ~key:ident ~data:value; next }
;;

let add_with t ~attrs = With_ { attrs; next = t }

let merge t bindings =
  match t with
  | With_ _ | Empty -> Let { bindings; next = t }
  | Let { bindings = old_bindings; next } ->
    let bindings =
      Map.merge_by_case old_bindings bindings ~first:Keep ~second:Keep ~both:Keep_second
    in
    Let { bindings; next }
;;

let rec find par t ~ident =
  match t with
  | Empty -> Null
  | Let { bindings; next } ->
    (match Map.find_or_null bindings ident with
     | This res -> This res
     | Null -> find par next ~ident)
  | With_ { attrs; next } ->
    (match Value.recursive_force par attrs with
     | Attrs { attrs } ->
       (match Map.find_or_null attrs ident with
        | This res -> This res
        | Null -> find par next ~ident)
     | value ->
       raise_s [%message "Expected a set in `with`, but got" ~_:(value : Value.t)])
;;
