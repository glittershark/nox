open! Core
open! Import

type t = Types.env =
  | Root of
      { toplevel : Value.t Ident.Id_table.t
      ; directory : File_path.Absolute.t
      ; store : Store.t
      }
  | Frame1 of
      { value : Value.t
      ; parent : t
      }
  | Frame of
      { values : Value.t iarray
      ; parent : t
      }

let create ~directory ~store = Root { toplevel = Ident.Id_table.empty; directory; store }

let with_toplevel t toplevel =
  match t with
  | Root { toplevel = _; directory; store } -> Root { toplevel; directory; store }
  | Frame1 _ | Frame _ -> raise_s [%message "Env.with_toplevel: not a root"]
;;

let rec root t =
  match t with
  | Root { toplevel; directory; store } -> #(toplevel, directory, store)
  | Frame1 { parent; value = _ } | Frame { parent; values = _ } -> root parent
;;

let toplevel t =
  let #(toplevel, _, _) = root t in
  toplevel
;;

let directory t =
  let #(_, directory, _) = root t in
  directory
;;

let store t =
  let #(_, _, store) = root t in
  store
;;

let[@inline] bind t values = Frame { values; parent = t }
let[@inline] bind1 t value = Frame1 { value; parent = t }

let rec lookup t ~depth ~index =
  match t with
  | Frame1 { value; parent } ->
    if depth = 0 then value else lookup parent ~depth:(depth - 1) ~index
  | Frame { values; parent } ->
    if depth = 0
    then Iarray.unsafe_get values index
    else lookup parent ~depth:(depth - 1) ~index
  | Root _ -> raise_s [%message "Env.lookup: past the root" (depth : int) (index : int)]
;;

let find_with par t ~loc ~ident ~withs =
  let found =
    Iarray.find_map_or_null withs ~f:(fun depth ->
      (* TODO: A [with] of something that isn't an attrset should be reported at the
         [with] expression, not at the identifier that made us force it. *)
      let #{ Value.Attrs.attrs; origin = _ } =
        Value.to_attrs_exn par ~loc (lookup t ~depth ~index:0)
      in
      Map.find_or_null attrs ident)
  in
  match found with
  | This v -> v
  | Null ->
    Diagnostic.raise
      ~loc
      [%string "undefined variable %{Diagnostic.quote (Ident.name ident)}"]
;;
