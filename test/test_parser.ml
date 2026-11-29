open! Core
open Expect_test_helpers_core

let test ?cr expr =
  require_does_not_raise ?cr (fun () ->
    let res = Nox.Parser.parse_string expr in
    print_s [%sexp (res : Nox.Ast.expr)])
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

let%expect_test "function application" =
  test {| toString config.services.sshd.port |};
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Ident toString))))
        (args (((
          desc (
            Select
            (source ((desc (Ident config))))
            (path (
              (Ident_attr services)
              (Ident_attr sshd)
              (Ident_attr port)))
            (default ())))))))))
    |}]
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
  test
    {|"foo ${toString config.services.sshd.port} ${toString config.services.httpd.port} ${config.hostName}"|};
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Lit "foo ")
            (Interp ((
              desc (
                Apply
                (func ((desc (Ident toString))))
                (args (((
                  desc (
                    Select
                    (source ((desc (Ident config))))
                    (path (
                      (Ident_attr services)
                      (Ident_attr sshd)
                      (Ident_attr port)))
                    (default ()))))))))))
            (Lit " ")
            (Interp ((
              desc (
                Apply
                (func ((desc (Ident toString))))
                (args (((
                  desc (
                    Select
                    (source ((desc (Ident config))))
                    (path (
                      (Ident_attr services)
                      (Ident_attr httpd)
                      (Ident_attr port)))
                    (default ()))))))))))
            (Lit " ")
            (Interp ((
              desc (
                Select
                (source ((desc (Ident config))))
                (path ((Ident_attr hostName)))
                (default ()))))))))))
    |}]
;;

let%expect_test "with" =
  test {|with builtins; stuff|};
  [%expect {| ((desc (With (attrs ((desc (Ident builtins)))) (body ((desc (Ident stuff))))))) |}];
  test {|with builtins; with other; more stuff|};
  [%expect {|
    ((
      desc (
        With
        (attrs ((desc (Ident builtins))))
        (body ((
          desc (
            With
            (attrs ((desc (Ident other))))
            (body ((
              desc (
                Apply
                (func ((desc (Ident more))))
                (args (((desc (Ident stuff))))))))))))))))
    |}];
  test {|with getStuff thing.thing; with more stuff; other things|};
  [%expect
    {|
    ((
      desc (
        With
        (attrs ((
          desc (
            Apply
            (func ((desc (Ident getStuff))))
            (args (((
              desc (
                Select
                (source ((desc (Ident thing))))
                (path ((Ident_attr thing)))
                (default ()))))))))))
        (body ((
          desc (
            With
            (attrs ((
              desc (
                Apply
                (func ((desc (Ident more))))
                (args (((desc (Ident stuff)))))))))
            (body ((
              desc (
                Apply
                (func ((desc (Ident other))))
                (args (((desc (Ident things))))))))))))))))
    |}]
;;
