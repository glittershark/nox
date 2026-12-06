open! Core
open! Import

let mk1 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make1 name impl)
;;

let mk2 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make2 name impl)
;;

let mk3 name impl =
  let name = Ident.of_string name in
  name, Value.Builtin (Builtin.make3 name impl)
;;

let builtins =
  [ mk1 "isNull" (fun par ~env:_ value -> Bool (Value.is_null par value))
  ; mk1 "head" (fun par ~env:_ list ->
      let list = Value.to_list_exn par list in
      if Iarray.is_empty list
      then raise_s [%message "'builtins.head' called on an empty list"]
      else Iarray.get list 0)
  ; mk2 "sub" (fun par ~env:_ #(a, b) -> Value.minus par a b)
  ; mk3 "substring" (fun par ~env:_ #(start, len, s) ->
      let start = Value.to_int_exn par start in
      if start < 0 then raise_s [%message "negative start position in 'substring'"];
      let len = Value.to_int_exn par len in
      let s =
        Value.coerce_to_string par ~kind:Value.Coercion_kind.for_string_interpolation s
      in
      if start >= String.length s
      then String ""
      else (
        (* A negative length means "to the end of the string" *)
        let rest = String.length s - start in
        let len = if len < 0 then rest else Int.min len rest in
        String (String.sub s ~pos:start ~len)))
  ]
  |> Value.Attrs.of_alist_exn
  |> Value.Attrs
;;

let add_to_env env = Env.set env ~ident:(Ident.of_string "builtins") ~value:builtins
