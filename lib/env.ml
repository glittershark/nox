open! Core
open! Import

type t = Types.env =
  { bindings : Value.t Ident.Id_map.t
  ; toplevel : Value.t Ident.Id_table.t
  ; withs : Value.t list
  ; directory : File_path.Absolute.t
  }
[@@deriving fields ~getters]

let create ~directory =
  { bindings = Ident.Id_map.empty
  ; toplevel = Ident.Id_table.empty
  ; withs = []
  ; directory
  }
;;

let with_toplevel t toplevel = { t with toplevel }
let with_bindings t bindings = { t with bindings }

let[@inline] set t ~ident ~value =
  { t with bindings = Ident.Id_map.set t.bindings ~key:ident ~data:value }
;;

let add_with t ~attrs = { t with withs = attrs :: t.withs }

let merge t bindings =
  { t with
    bindings =
      Map.fold bindings ~init:t.bindings ~f:(fun ~key ~data bindings ->
        Ident.Id_map.set bindings ~key ~data)
  }
;;

let[@inline] find_bound t ~ident =
  match Ident.Id_map.find t.bindings ident with
  | This res -> This res
  | Null -> Ident.Id_table.find t.toplevel ident
;;

let[@inline] find par t ~loc ~ident =
  match find_bound t ~ident with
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

let[@inline] find_exn par t ~loc ~ident =
  match find par t ~loc ~ident with
  | Null ->
    Diagnostic.raise
      ~loc
      [%string "undefined variable %{Diagnostic.quote (Ident.name ident)}"]
  | This v -> v
;;
