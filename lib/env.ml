open! Core
open! Import

type t = Types.env =
  { bindings : Value.t Ident.Map.t
  ; withs : Value.t list
  ; directory : File_path.Absolute.t
  }
[@@deriving fields ~getters]

let create ~directory = { bindings = Ident.Map.empty; withs = []; directory }
let set t ~ident ~value = { t with bindings = Map.set t.bindings ~key:ident ~data:value }
let add_with t ~attrs = { t with withs = attrs :: t.withs }

let merge t bindings =
  { t with
    bindings =
      Map.merge_by_case t.bindings bindings ~first:Keep ~second:Keep ~both:Keep_second
  }
;;

let find_bound t ~ident = Map.find_or_null t.bindings ident

let find par t ~ident =
  match Map.find_or_null t.bindings ident with
  | This res -> This res
  | Null ->
    List.find_map_or_null t.withs ~f:(fun attrs ->
      match Value.recursive_force par attrs with
      | Attrs { attrs } -> Map.find_or_null attrs ident
      | value ->
        raise_s [%message "Expected a set in `with`, but got" ~_:(value : Value.t)])
    [@nontail]
;;

let find_exn par t ~ident =
  match find par t ~ident with
  | Null -> raise_s [%message "Identifier not bound" (ident : Ident.t)]
  | This v -> v
;;
