open! Core
open! Import

type t = Types.env =
  { bindings : (Ident.t, Value.t, Ident.By_id.comparator_witness) Map.t
  ; withs : Value.t list
  ; directory : File_path.Absolute.t
  }
[@@deriving fields ~getters]

let create ~directory =
  { bindings = Map.empty (module Ident.By_id); withs = []; directory }
;;

let set t ~ident ~value = { t with bindings = Map.set t.bindings ~key:ident ~data:value }
let add_with t ~attrs = { t with withs = attrs :: t.withs }

let merge t bindings =
  { t with
    bindings =
      Map.fold bindings ~init:t.bindings ~f:(fun ~key ~data bindings ->
        Map.set bindings ~key ~data)
  }
;;

let find_bound t ~ident = Map.find_or_null t.bindings ident

let find par t ~loc ~ident =
  match Map.find_or_null t.bindings ident with
  | This res -> This res
  | Null ->
    List.find_map_or_null t.withs ~f:(fun attrs ->
      (* TODO: A [with] of something that isn't an attrset should be reported at the
         [with] expression, not at the identifier that made us force it. [withs] would
         need to record where each one came from. *)
      let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc attrs in
      Map.find_or_null attrs ident)
    [@nontail]
;;

let find_exn par t ~loc ~ident =
  match find par t ~loc ~ident with
  | Null ->
    Diagnostic.raise
      ~loc
      [%string "undefined variable %{Diagnostic.quote (Ident.name ident)}"]
  | This v -> v
;;
