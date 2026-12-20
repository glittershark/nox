open! Core
open Expect_test_helpers_core
module From_toml = Nox.From_toml

let loc = Nox.Location.none

module Result = struct
  type t = (Sexp.t, string) Result.t [@@deriving equal, sexp_of]
end

let result f : Result.t =
  match f () with
  | value -> Ok ([%sexp_of: Nox.Value.t] value)
  | exception Nox.Diagnostic.Error error -> Error error.message
;;

let%expect_test "parsing a document in parts is the same as parsing it in order" =
  (* Lines that make documents with every kind of header and value, where tables are
     opened again and defined twice, and where lines that look like headers are inside
     strings and arrays *)
  let lines =
    [| "a = 1"
     ; "b = \"x\""
     ; "c.d = 2"
     ; "t.z = 3"
     ; "v.x = 4"
     ; "u.k = 5"
     ; "sub.y = 6"
     ; "w = 7"
     ; "arr = 1"
     ; "x = { a = 1 }"
     ; "[t]"
     ; "[t.u]"
     ; "[u.v.w]"
     ; "[u]"
     ; "[[arr]]"
     ; "[arr.sub]"
     ; "[[arr.inner]]"
     ; "[[t]]"
     ; "  [ spaced . key ]"
     ; "[\"quoted\"]"
     ; "[t] # A comment"
     ; "m = \"\"\"\n[fake]\n\"\"\""
     ; "l = '''\n[[fake]]\nk = 1\n'''"
     ; "n = [\n[1],\n[2]\n]"
     ; "# A comment"
     ; ""
     ; "bad line"
     ; "e = 1979-05-27"
     ; "s = \"\\u0000\""
     ; "[unterminated"
    |]
  in
  let%quick_test prop
    (picks : int list)
    (part_length : (int[@generator Int.gen_incl 1 40]))
    =
    let toml =
      List.map picks ~f:(fun i -> lines.(i % Array.length lines))
      |> String.concat ~sep:"\n"
    in
    require_equal
      (module Result)
      (result (fun () ->
         From_toml.For_testing.in_parts Parallel.sequential ~loc ~part_length toml))
      (result (fun () -> From_toml.For_testing.sequential ~loc toml))
      ~message:toml
  in
  [%expect {| |}]
;;

let%expect_test "a document that's big enough to be parsed in parts" =
  let toml =
    List.init 2000 ~f:(fun i ->
      [%string
        {|
[[package]]
name = "package-%{i#Int}"
dependencies = [
  "package-%{i + 1#Int}",
]
[package.metadata]
index = %{i#Int}
|}])
    |> String.concat
  in
  print_s [%sexp (String.length toml : int)];
  [%expect {| 204673 |}];
  require_equal
    (module Result)
    (result (fun () -> From_toml.from_toml Parallel.sequential ~loc toml))
    (result (fun () -> From_toml.For_testing.sequential ~loc toml));
  [%expect {| |}];
  (* An error in a later part is the error from parsing in order *)
  let toml = toml ^ "\n[[package]]\nname = 1\nname = 2\n" in
  print_s
    [%sexp
      (result (fun () -> From_toml.from_toml Parallel.sequential ~loc toml) : Result.t)];
  [%expect {| (Error "while parsing TOML: line 16004: key 'name' is already defined") |}]
;;
