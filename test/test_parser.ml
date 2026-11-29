open! Core
open Expect_test_helpers_core

let test expr =
  let res = Nox.Parser.parse_string expr in
  print_s [%sexp (res : Nox.Ast.expr)]
;;

let%expect_test "floats" =
  test "1.234";
  [%expect {| ((desc (Lit (Float 1.234)))) |}];
  test "-5.678";
  [%expect {| ((desc (Lit (Float -5.678)))) |}];
  test "-5.678E4";
  [%expect {| ((desc (Lit (Float -56780)))) |}];
  test "-5.678E+4";
  [%expect {| ((desc (Lit (Float -56780)))) |}];
  test "-5.678E-4";
  [%expect {| ((desc (Lit (Float -0.0005678)))) |}]
;;

let%expect_test "strings" =
  let s = {|"\\"|} in
  print_s [%sexp { s : string; length = (String.length s : int) }];
  [%expect {|
    ((s      "\"\\\\\"")
     (length 4))
    |}];
  test s;
  [%expect {| ((desc (Lit (String \)))) |}]
;;

let%expect_test "attr select" =
  test "foo.bar";
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((Ident_attr bar)))
        (default ()))))
    |}];
  test "foo.bar.baz";
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path (
          (Ident_attr bar)
          (Ident_attr baz)))
        (default ()))))
    |}];
  test "foo.bar or 4";
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((Ident_attr bar)))
        (default (((desc (Lit (Integer 4)))))))))
    |}]
;;

let%expect_test "lists" =
  test "[]";
  [%expect {| ((desc (List ()))) |}];
  test "[ 1 2 3 ]";
  [%expect
    {|
    ((
      desc (
        List (
          ((desc (Lit (Integer 1))))
          ((desc (Lit (Integer 2))))
          ((desc (Lit (Integer 3))))))))
    |}];
  test "[ 1 [2 3] 4 ]";
  [%expect
    {|
    ((
      desc (
        List (
          ((desc (Lit (Integer 1))))
          ((desc (List (((desc (Lit (Integer 2)))) ((desc (Lit (Integer 3))))))))
          ((desc (Lit (Integer 4))))))))
    |}]
;;

let%expect_test "attrsets" =
  test {|{ "" = 1; }|};
  [%expect {| ((desc (Attrset ((((String_attr "")) ((desc (Lit (Integer 1))))))))) |}]
;;

let%expect_test "string interpolation" =
  test {|"foo ${bar.baz}"|};
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Lit "foo ")
            (Interp ((
              desc (
                Select
                (source ((desc (Ident bar))))
                (path ((Ident_attr baz)))
                (default ()))))))))))
    |}];
  test {|"a${x}b${y}c"|};
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Lit a)
            (Interp ((desc (Ident x))))
            (Lit b)
            (Interp ((desc (Ident y))))
            (Lit c))))))
    |}];
  test {|"${ {a = "in${"ner"}";}.a } done"|};
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Interp ((
              desc (
                Select
                (source ((
                  desc (
                    Attrset ((
                      ((Ident_attr a))
                      ((
                        desc (
                          String_lit (
                            parts ((Lit in) (Interp ((desc (Lit (String ner))))))))))))))))
                (path ((Ident_attr a)))
                (default ())))))
            (Lit " done"))))))
    |}];
  test {|"\${not} $$ $x \"q\""|};
  [%expect {| ((desc (Lit (String "${not} $$ $x \"q\"")))) |}];
  test {|""|};
  [%expect {| ((desc (Lit (String "")))) |}];
  require_does_not_raise ~cr:CR_soon (fun () ->
    test
      {|"foo ${toString config.services.sshd.port} ${toString config.services.httpd.port} ${config.hostName}\"|});
  [%expect
    {|
    (* CR-soon require-failed: test/test_parser.ml:LINE:COL.
       Do not 'X' this CR; instead make the required property true,
       which will make the CR disappear.  For more information, see
       [Expect_test_helpers_base.require]. *)
    ("unexpectedly raised" (
      "Line 1, characters 22-23:\n1 | \"foo ${toString config.services.sshd.port} ${toString config.services.httpd.port} ${config.hostName}\\\"\n                          ^\nError: [parser] unexpected token\n"))
    |}]
;;
