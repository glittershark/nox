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

(* A pair that can be returned from a parallel task *)
let converted json context : Jsonaf.t * String_context.t or_null = json, context

(* Lists and attrsets have their elements converted in parallel *)
let rec convert par ~env ~loc value : #(Jsonaf.t * String_context.t or_null) =
  match Value.recursive_force par value with
  | Null -> #(`Null, Null)
  | True -> #(`True, Null)
  | False -> #(`False, Null)
  | Integer i -> #(`Number (I64.to_string i), Null)
  | Float f -> #(float f, Null)
  | (String s | String_with_context { s; context = _ }) as v ->
    #(string ~loc s, Value.context v)
  | Path p ->
    let path = Store.add_path (Env.store env) ~loc p in
    #(string ~loc (Store_path.to_string path), String_context.of_list [ Opaque { path } ])
  | Attrs #{ attrs; origin = _ } as v when Map.mem attrs Ident.Predef.to_string ->
    let #(s, context) =
      Eval.coerce_to_string_with_context
        par
        ~env
        ~loc
        ~kind:Value.Coercion_kind.without_importing_paths
        v
    in
    #(string ~loc s, context)
  | Attrs #{ attrs; origin = _ } ->
    (match Map.find_or_null attrs Ident.Predef.out_path with
     | This out_path -> convert par ~env ~loc out_path
     | Null ->
       let elements =
         Parallel.Map.map par attrs ~f:(fun par ~key:_ ~data ->
           let #(json, context) = convert par ~env ~loc data in
           converted json context)
       in
       let context = stack_ (ref Null) in
       (* Attrsets are ordered by name, which is the order Nix prints them in *)
       let fields =
         Map.fold_right elements ~init:[] ~f:(fun ~key ~data:(json, c) fields ->
           context := String_context.union_or_null !context c;
           (Ident.name key, json) :: fields)
       in
       #(`Object fields, !context))
  | List elts ->
    let elements =
      Parallel.Arrays.Iarray.of_iarray elts
      |> Parallel.Arrays.Iarray.map par ~f:(fun par elt ->
        let #(json, context) = convert par ~env ~loc elt in
        converted json context)
      |> Parallel.Arrays.Iarray.to_iarray
    in
    let context = stack_ (ref Null) in
    let elements =
      Iarray.fold_right elements ~init:[] ~f:(fun (json, c) elements ->
        context := String_context.union_or_null !context c;
        json :: elements)
    in
    #(`Array elements, !context)
  | Builtin builtin ->
    (match
       Diagnostic.raise
         ~loc
         [%string
           "cannot convert the built-in function '%{Builtin.name builtin#Ident}' to JSON"]
     with
     | (_ : Nothing.t) -> .)
  | (Lambda _ | Thunk _) as v ->
    (match
       Diagnostic.raise ~loc [%string "cannot convert %{Value.type_name v} to JSON"]
     with
     | (_ : Nothing.t) -> .)
;;

let to_jsonaf par ~env ~loc value = convert par ~env ~loc value [@nontail]
let to_string = jsonaf_to_string

let to_json par ~env ~loc value =
  let #(json, context) = to_jsonaf par ~env ~loc value in
  #(to_string json, context)
;;
