open! Core
open! Ox
open! Import

(* A float as nlohmann/json, which Nix uses, prints it: the shortest digits that read back
   as the same float, written out in full when the decimal point is near them and with an
   exponent otherwise. Infinities and NaN aren't JSON, and are [null]. *)
let float f : Jsonaf.t =
  if not (Float.is_finite f)
  then `Null
  else if Float.equal f 0.
  then `Number (if Float.ieee_negative f then "-0.0" else "0.0")
  else (
    let out = Buffer.create 24 in
    if Float.is_negative f then Buffer.add_char out '-';
    let f = Float.abs f in
    (* [d.ddde±x], with as few digits as round-trip *)
    let rec shortest precision =
      let s = sprintf "%.*e" precision f in
      if precision >= 16 || Float.equal (Float.of_string s) f
      then s
      else shortest (precision + 1)
    in
    let s = shortest 0 in
    let e = String.index_exn s 'e' in
    let digits = String.filter (String.prefix s e) ~f:Char.is_digit in
    let ndigits = String.length digits in
    (* Where the decimal point goes in [digits] *)
    let point = Int.of_string (String.drop_prefix s (e + 1)) + 1 in
    let add_zeros n = Buffer.add_string out (String.make n '0') in
    if ndigits <= point && point <= 15
    then (
      Buffer.add_string out digits;
      add_zeros (point - ndigits);
      Buffer.add_string out ".0")
    else if 0 < point && point <= 15
    then (
      Buffer.add_string out (String.prefix digits point);
      Buffer.add_char out '.';
      Buffer.add_string out (String.drop_prefix digits point))
    else if -4 < point && point <= 0
    then (
      Buffer.add_string out "0.";
      add_zeros (-point);
      Buffer.add_string out digits)
    else (
      Buffer.add_char out digits.[0];
      if ndigits > 1
      then (
        Buffer.add_char out '.';
        Buffer.add_string out (String.drop_prefix digits 1));
      let exponent = point - 1 in
      Buffer.add_string out (if exponent < 0 then "e-" else "e+");
      (* At least two digits *)
      Buffer.add_string out (sprintf "%02d" (Int.abs exponent)));
    `Number (Buffer.contents out))
;;

let string ~loc s : Jsonaf.t =
  if not (String.Utf8.is_valid s)
  then Diagnostic.raise ~loc "JSON serialization error: invalid UTF-8 string";
  `String s
;;

(* SAFETY: Jsonaf's serializer only writes to a buffer that it creates, and reads
   immutable tables, but it isn't marked portable *)
let jsonaf_to_string : (Jsonaf.t @ local -> string) @ portable =
  Obj.magic_portable Jsonaf.to_string
;;

let to_json par ~env ~loc value =
  let context = ref Null in
  let add_context c = context := String_context.union_or_null !context c in
  let rec convert value : Jsonaf.t =
    match Value.recursive_force par value with
    | Null -> `Null
    | True -> `True
    | False -> `False
    | Integer i -> `Number (I64.to_string i)
    | Float f -> float f
    | (String s | String_with_context { s; context = _ }) as v ->
      add_context (Value.context v);
      string ~loc s
    | Path p ->
      let path = Store.add_path (Env.store env) ~loc p in
      add_context (String_context.of_list [ Opaque { path } ]);
      string ~loc path
    | Attrs { attrs } as v when Map.mem attrs Ident.Predef.to_string ->
      let #(s, c) =
        Eval.coerce_to_string_with_context
          par
          ~env
          ~loc
          ~kind:Value.Coercion_kind.without_importing_paths
          v
      in
      add_context c;
      string ~loc s
    | Attrs { attrs } ->
      (match Map.find attrs Ident.Predef.out_path with
       | Some out_path -> convert out_path
       | None ->
         (* Attrsets are ordered by name, which is the order Nix prints them in *)
         `Object
           (Map.fold attrs ~init:[] ~f:(fun ~key ~data acc ->
              (Ident.name key, convert data) :: acc)
            |> List.rev))
    | List elts -> `Array (Iarray.to_list elts |> List.map ~f:convert)
    | Builtin builtin ->
      Diagnostic.raise
        ~loc
        [%string
          "cannot convert the built-in function '%{Builtin.name builtin#Ident}' to JSON"]
    | (Lambda _ | Thunk _) as v ->
      Diagnostic.raise ~loc [%string "cannot convert %{Value.type_name v} to JSON"]
  in
  let json = convert value in
  #(jsonaf_to_string json, !context)
;;
