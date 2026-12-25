open! Core
open! Ox
open! Import

type number =
  | Integer of i64
  | Float of float
  (* A positive integer that fits in 64 bits unsigned but not signed, which Nix rejects
     rather than make a float *)
  | Unsigned_out_of_range of string
  | Float_overflow of string

(* Whether [s] matches JSON's number grammar,
   [-?(0|[1-9][0-9]* )(.[0-9]+)?([eE][+-]?[0-9]+)?], and if so whether it's an integer:
   has neither a fraction nor an exponent *)
let classify s : [ `Integer | `Float | `Invalid ] =
  let len = String.length s in
  let digits i =
    let mutable j = i in
    while j < len && Char.is_digit (String.unsafe_get s j) do
      j <- j + 1
    done;
    j
  in
  let i = if len > 0 && Char.equal (String.unsafe_get s 0) '-' then 1 else 0 in
  let int_end =
    if i < len && Char.equal (String.unsafe_get s i) '0' then i + 1 else digits i
  in
  if int_end = i
  then `Invalid
  else (
    let frac_end =
      if int_end < len && Char.equal (String.unsafe_get s int_end) '.'
      then (
        let j = digits (int_end + 1) in
        if j = int_end + 1 then -1 else j)
      else int_end
    in
    if frac_end < 0
    then `Invalid
    else (
      let exp_end =
        if frac_end < len
           && (Char.equal (String.unsafe_get s frac_end) 'e'
               || Char.equal (String.unsafe_get s frac_end) 'E')
        then (
          let sign_end =
            if frac_end + 1 < len
               && (Char.equal (String.unsafe_get s (frac_end + 1)) '+'
                   || Char.equal (String.unsafe_get s (frac_end + 1)) '-')
            then frac_end + 2
            else frac_end + 1
          in
          let j = digits sign_end in
          if j = sign_end then -1 else j)
        else frac_end
      in
      if exp_end <> len then `Invalid else if exp_end = int_end then `Integer else `Float))
;;

let max_uint64 = "18446744073709551615"

(* [s] is all digits, without leading zeros *)
let fits_in_uint64 s =
  let len = String.length s in
  len < String.length max_uint64
  || (len = String.length max_uint64 && String.( <= ) s max_uint64)
;;

let float s =
  let f = Float.of_string s in
  if Float.is_finite f then Float f else Float_overflow s
;;

let number s : (number, string) result =
  match classify s with
  | `Invalid -> Error [%string "invalid number '%{s}'"]
  | `Float -> Ok (float s)
  | `Integer ->
    (match Int64.of_string s with
     | i -> Ok (Integer (I64.unbox i))
     | exception _ when (not (Char.equal s.[0] '-')) && fits_in_uint64 s ->
       Ok (Unsigned_out_of_range s)
     | exception _ -> Ok (float s))
;;

(* SAFETY: each call builds its own parser, and parses into a fresh buffer, so nothing
   mutable is shared between calls *)
let parse : (string -> (number Jsonaf_kernel.Expert.t, string) result) @ portable =
  Obj.magic_portable (fun json ->
    Angstrom.parse_string ~consume:All (Jsonaf_kernel.Expert.Parser.create number) json)
;;

(* Nix strings can't contain NUL, which JSON can escape as [\u0000] *)
let check_string ~loc s =
  if String.mem s '\000'
  then (
    let shown = String.substr_replace_all s ~pattern:"\000" ~with_:"\u{2400}" in
    Diagnostic.raise
      ~loc
      [%string
        "input string %{Diagnostic.quote shown} cannot be represented as Nix string \
         because it contains null bytes"]);
  s
;;

let rec to_value ~loc (json : number Jsonaf_kernel.Expert.t) : Value.t =
  match json with
  | `Null -> Null
  | `True -> True
  | `False -> False
  | `Number (Integer i) -> Value.of_i64 i
  | `Number (Float f) -> Float f
  | `Number (Unsigned_out_of_range s) ->
    Diagnostic.raise
      ~loc
      [%string "unsigned json number %{s} outside of Nix integer range"]
  | `Number (Float_overflow s) ->
    Diagnostic.raise
      ~loc
      [%string "while decoding a JSON string: number overflow parsing '%{s}'"]
  | `String s -> String (check_string ~loc s)
  | `Array elts -> List (Iarray.of_list_map elts ~f:(to_value ~loc))
  | `Object fields ->
    (* [Map.of_alist_reduce] passes duplicate keys' values in order, so the last wins *)
    Attrs
      #{ origin = Unknown
       ; attrs =
           List.map fields ~f:(fun (name, v) ->
             Ident.of_string (check_string ~loc name), to_value ~loc v)
           |> Ident.Map.of_alist_reduce ~f:(fun _ last -> last)
       }
;;

let from_json ~loc json =
  match parse json with
  | Ok json -> to_value ~loc json
  | Error message ->
    Diagnostic.raise ~loc [%string "while decoding a JSON string: %{message}"]
;;
