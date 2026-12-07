open! Core
open! Expect_test_helpers_core

(* Rendering diagnostics with grace, directly from [Diagnostic.t]s, for the features that
   evaluation errors don't use much *)

let source = "let\n  x = 1;\n  y = x + true;\nin\ny\n"

(* The location of [sub] (which must appear exactly once) in [source] *)
let loc sub =
  let start = String.substr_index_exn source ~pattern:sub in
  let position cnum : Lexing.position =
    let before = String.prefix source cnum in
    { pos_fname = ""
    ; pos_lnum = 1 + String.count before ~f:(Char.equal '\n')
    ; pos_bol =
        (match String.rindex before '\n' with
         | Some i -> i + 1
         | None -> 0)
    ; pos_cnum = cnum
    }
  in
  Nox.Location.of_positions (position start, position (start + String.length sub))
;;

let diagnostic =
  Nox.Diagnostic.create
    ~loc:(loc "x + true")
    ~labels:[ { loc = loc "x = 1"; message = "x is defined here" } ]
    ~notes:[ "while evaluating the attribute 'y'" ]
    "cannot add a Boolean to an integer"
;;

let%expect_test "labels and notes" =
  print_endline (Nox.Report.to_string ~string_source:source diagnostic);
  [%expect
    {|
    error: cannot add a Boolean to an integer
        ┌─ «string»:3:7
      2 │    x = 1;
        │    ----- x is defined here
      3 │    y = x + true;
        │        ^^^^^^^^
        = while evaluating the attribute 'y'
    |}];
  print_endline (Nox.Report.to_string_compact ~string_source:source diagnostic);
  [%expect
    {|
    «string»:3:7: error: cannot add a Boolean to an integer
     = while evaluating the attribute 'y'
    |}]
;;

let%expect_test "without the source, locations are shown in notes" =
  print_endline (Nox.Report.to_string diagnostic);
  [%expect
    {|
    error: cannot add a Boolean to an integer
        = at «string»:3:7
        = at «string»:2:3: x is defined here
        = while evaluating the attribute 'y'
    |}];
  print_s [%sexp (Nox.Diagnostic.Error diagnostic : exn)];
  [%expect {| (Nox.Diagnostic.Error "3:7: cannot add a Boolean to an integer") |}]
;;

let%expect_test "without a location" =
  print_endline
    (Nox.Report.to_string (Nox.Diagnostic.create ~loc:Nox.Location.none "kaboom"));
  [%expect {| error: kaboom |}]
;;
