open! Core
open Expect_test_helpers_core

let test ?cr expr =
  require_does_not_raise ?cr (fun () ->
    let res = Nox.Parser.parse_string expr in
    print_s [%sexp (res : Nox.Ast.expr)])
;;

let test_fails expr = require_does_raise (fun () -> Nox.Parser.parse_string expr)

let%expect_test "ints" =
  test "4";
  [%expect {| ((desc (Lit (Integer 4)))) |}]
;;

let%expect_test "floats" =
  test "1.234";
  [%expect {| ((desc (Lit (Float 1.234)))) |}];
  test "-5.678";
  [%expect {| ((desc (Negate ((desc (Lit (Float 5.678))))))) |}];
  test "-5.678E4";
  [%expect {| ((desc (Negate ((desc (Lit (Float 56780))))))) |}];
  test "-5.678E+4";
  [%expect {| ((desc (Negate ((desc (Lit (Float 56780))))))) |}];
  test "-5.678E-4";
  [%expect {| ((desc (Negate ((desc (Lit (Float 0.0005678))))))) |}];
  test ".5";
  [%expect {| ((desc (Lit (Float 0.5)))) |}];
  test "0.5";
  [%expect {| ((desc (Lit (Float 0.5)))) |}];
  test "1.";
  [%expect {| ((desc (Lit (Float 1)))) |}];
  test "1.e5";
  [%expect {| ((desc (Lit (Float 100000)))) |}];
  test ".5e2";
  [%expect {| ((desc (Lit (Float 50)))) |}];
  test "1.5e+3";
  [%expect {| ((desc (Lit (Float 1500)))) |}]
;;

(* Inputs which look like numbers, but which nix's lexer splits into several tokens *)
let%expect_test "not-quite floats" =
  (* An exponent needs a decimal point *)
  test "1e20";
  [%expect
    {|
    ((
      desc (Apply (func ((desc (Lit (Integer 1))))) (args (((desc (Ident e20))))))))
    |}];
  (* Only one leading zero *)
  test "01.5";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Lit (Integer 1)))))
        (args (((desc (Lit (Float 0.5)))))))))
    |}];
  (* An exponent needs digits, and no underscores *)
  test "1.5e";
  [%expect
    {| ((desc (Apply (func ((desc (Lit (Float 1.5))))) (args (((desc (Ident e)))))))) |}];
  test "1.5e1_0";
  [%expect
    {| ((desc (Apply (func ((desc (Lit (Float 15))))) (args (((desc (Ident _0)))))))) |}];
  test "1.5.5";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Lit (Float 1.5)))))
        (args (((desc (Lit (Float 0.5)))))))))
    |}];
  (* There are no negative literals, so this is subtraction *)
  test "1-1.5";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Lit (Integer 1)))))
        (op Minus)
        (rhs ((desc (Lit (Float 1.5))))))))
    |}];
  test "1-1";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Lit (Integer 1)))))
        (op Minus)
        (rhs ((desc (Lit (Integer 1))))))))
    |}];
  (* ...and negation isn't allowed in list elements *)
  test_fails "[ -1 ]";
  [%expect
    {| ("Line 1, characters 2-3:\n1 | [ -1 ]\n      ^\nError: [parser] unexpected token\n") |}];
  test_fails "[ -1.5 ]";
  [%expect
    {| ("Line 1, characters 2-3:\n1 | [ -1.5 ]\n      ^\nError: [parser] unexpected token\n") |}]
;;

let%expect_test "strings" =
  let s = {|"\\"|} in
  print_s [%sexp { s : string; length = (String.length s : int) }];
  [%expect {|
    ((s      "\"\\\\\"")
     (length 4))
    |}];
  test s;
  [%expect {| ((desc (String_lit (parts ((Lit \)))))) |}]
;;

let%expect_test "identifiers" =
  test "_foo";
  [%expect {| ((desc (Ident _foo))) |}];
  test "__foo";
  [%expect {| ((desc (Ident __foo))) |}];
  test "'foo";
  [%expect {| ((desc (Ident 'foo))) |}];
  test "foo'";
  [%expect {| ((desc (Ident foo'))) |}]
;;

let%expect_test "dynamic attrs" =
  test "foo.${bar}";
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((String_attr ((Interp ((desc (Ident bar))))))))
        (default ()))))
    |}];
  test {|foo.${"a" + "b"}.c|};
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path (
          (String_attr ((
            Interp ((
              desc (
                Bin_op
                (lhs ((desc (String_lit (parts ((Lit a)))))))
                (op Plus)
                (rhs ((desc (String_lit (parts ((Lit b)))))))))))))
          (Ident_attr c)))
        (default ()))))
    |}];
  test "foo ? ${bar}";
  [%expect
    {|
    ((
      desc (
        Has_attr
        (scrutinee ((desc (Ident foo))))
        (attr_path ((String_attr ((Interp ((desc (Ident bar)))))))))))
    |}];
  test "{ ${foo} = 1; a.${b}.c = 2; }";
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Plain (
              ((String_attr ((Interp ((desc (Ident foo)))))))
              ((desc (Lit (Integer 1))))))
            (Plain (
              ((Ident_attr a)
               (String_attr ((Interp ((desc (Ident b))))))
               (Ident_attr c))
              ((desc (Lit (Integer 2))))))))
          (recursive false)))))
    |}];
  (* The [}] closing the interpolation doesn't close the attrset *)
  test "{ ${foo} = { }; }";
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs ((
            Plain (
              ((String_attr ((Interp ((desc (Ident foo)))))))
              ((desc (Attrset ((attrs ()) (recursive false)))))))))
          (recursive false)))))
    |}];
  (* [${"a"}] is static, the same as ["a"] *)
  test {|foo.${"a"}|};
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((String_attr ((Lit a)))))
        (default ()))))
    |}];
  test {|foo.${""}|};
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((String_attr ())))
        (default ()))))
    |}];
  (* ...but other strings aren't *)
  test {|foo.${"${a}"}|};
  [%expect
    {|
    ((
      desc (
        Select
        (source ((desc (Ident foo))))
        (path ((
          String_attr ((
            Interp ((desc (String_lit (parts ((Interp ((desc (Ident a))))))))))))))
        (default ()))))
    |}];
  (* Dynamic attributes aren't allowed outside attribute paths *)
  test_fails "${foo}";
  [%expect
    {| ("Line 1, characters 0-2:\n1 | ${foo}\n    ^^\nError: [parser] unexpected token\n") |}];
  test_fails "foo.${a}${b}";
  [%expect
    {| ("Line 1, characters 8-10:\n1 | foo.${a}${b}\n            ^^\nError: [parser] unexpected token\n") |}]
;;

let%expect_test "dynamic attrs in inherit and let" =
  (* Static ones are allowed *)
  test {|{ inherit ${"a"} "b"; inherit (x) ${"c"}; }|};
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Inherit (
              (String_attr ((Lit a)))
              (String_attr ((Lit b)))))
            (Inherit_from
              (from ((desc (Ident x))))
              (attrs ((String_attr ((Lit c))))))))
          (recursive false)))))
    |}];
  test {|let ${"a"} = 1; "b" = 2; in a|};
  [%expect
    {|
    ((
      desc (
        Let
        (bindings (
          (Plain (((String_attr ((Lit a)))) ((desc (Lit (Integer 1))))))
          (Plain (((String_attr ((Lit b)))) ((desc (Lit (Integer 2))))))))
        (body ((desc (Ident a)))))))
    |}];
  test "let ${(''a'')} = 1; in a";
  [%expect
    {|
    ((
      desc (
        Let
        (bindings ((Plain (((String_attr ((Lit a)))) ((desc (Lit (Integer 1))))))))
        (body ((desc (Ident a)))))))
    |}];
  (* So are dynamic ones below the top level of a [let] binding *)
  test "let a.${x} = 1; in a";
  [%expect
    {|
    ((
      desc (
        Let
        (bindings ((
          Plain (
            ((Ident_attr a) (String_attr ((Interp ((desc (Ident x)))))))
            ((desc (Lit (Integer 1))))))))
        (body ((desc (Ident a)))))))
    |}];
  test_fails "{ inherit ${foo}; }";
  [%expect
    {| ("Line 1, characters 12-15:\n1 | { inherit ${foo}; }\n                ^^^\nError: [parser] unexpected token\n") |}];
  test_fails {|{ inherit (x) ${foo}; }|};
  [%expect
    {| ("Line 1, characters 16-19:\n1 | { inherit (x) ${foo}; }\n                    ^^^\nError: [parser] unexpected token\n") |}];
  test_fails {|{ inherit "${"a"}"; }|};
  [%expect
    {| ("Line 1, characters 11-13:\n1 | { inherit \"${\"a\"}\"; }\n               ^^\nError: [parser] unexpected token\n") |}];
  test_fails {|let ${"a" + ""} = 1; in a|};
  [%expect
    {| ("Line 1, characters 10-11:\n1 | let ${\"a\" + \"\"} = 1; in a\n              ^\nError: [parser] unexpected token\n") |}];
  test_fails {|let "${"a"}" = 1; in a|};
  [%expect
    {| ("Line 1, characters 5-7:\n1 | let \"${\"a\"}\" = 1; in a\n         ^^\nError: [parser] unexpected token\n") |}];
  test_fails {|let
  b = 1;
  ${"${"a"}"} = 1;
in a|};
  [%expect
    {| ("Line 3, characters 5-7:\n3 |   ${\"${\"a\"}\"} = 1;\n         ^^\nError: [parser] unexpected token\n") |}]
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
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs ((Plain (((String_attr ())) ((desc (Lit (Integer 1))))))))
          (recursive false)))))
    |}];
  test {|rec { foo = 1; bar = foo + 2; }|};
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Plain (((Ident_attr foo)) ((desc (Lit (Integer 1))))))
            (Plain (
              ((Ident_attr bar))
              ((
                desc (
                  Bin_op
                  (lhs ((desc (Ident foo))))
                  (op Plus)
                  (rhs ((desc (Lit (Integer 2))))))))))))
          (recursive true)))))
    |}];
  test {|{inherit x; y = z; }|};
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Inherit ((Ident_attr x)))
            (Plain (((Ident_attr y)) ((desc (Ident z)))))))
          (recursive false)))))
    |}];
  test {|{inherit x y z; p = q; }|};
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Inherit (
              (Ident_attr x)
              (Ident_attr y)
              (Ident_attr z)))
            (Plain (((Ident_attr p)) ((desc (Ident q)))))))
          (recursive false)))))
    |}];
  test {|{inherit (x) y z; p = q; }|};
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Inherit_from
              (from ((desc (Ident x))))
              (attrs (
                (Ident_attr y)
                (Ident_attr z))))
            (Plain (((Ident_attr p)) ((desc (Ident q)))))))
          (recursive false)))))
    |}]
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
                    Attrset (
                      (attrs ((
                        Plain (
                          ((Ident_attr a))
                          ((
                            desc (
                              String_lit (
                                parts (
                                  (Lit in)
                                  (Interp ((desc (String_lit (parts ((Lit ner))))))))))))))))
                      (recursive false))))))
                (path ((Ident_attr a)))
                (default ())))))
            (Lit " done"))))))
    |}];
  test {|"\${not} $$ $x \"q\""|};
  [%expect {| ((desc (String_lit (parts ((Lit "${not} $$ $x \"q\"")))))) |}];
  test {|""|};
  [%expect {| ((desc (String_lit (parts ())))) |}];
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
  [%expect
    {| ((desc (With (attrs ((desc (Ident builtins)))) (body ((desc (Ident stuff))))))) |}];
  test {|with builtins; with other; more stuff|};
  [%expect
    {|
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

let%expect_test "assert" =
  test "assert true; foo bar";
  [%expect
    {|
    ((
      desc (
        Assert
        (cond ((desc (Ident true))))
        (body ((
          desc (Apply (func ((desc (Ident foo)))) (args (((desc (Ident bar))))))))))))
    |}]
;;

let%expect_test "paths" =
  test "./foo";
  [%expect {| ((desc (Path_lit (parts ((Lit ./foo)))))) |}];
  test "./foo/bar.nix";
  [%expect {| ((desc (Path_lit (parts ((Lit ./foo/bar.nix)))))) |}];
  test "../foo";
  [%expect {| ((desc (Path_lit (parts ((Lit ../foo)))))) |}];
  test "/etc/nixos";
  [%expect {| ((desc (Path_lit (parts ((Lit /etc/nixos)))))) |}];
  test "a/b";
  [%expect {| ((desc (Path_lit (parts ((Lit a/b)))))) |}];
  test "import ./lib.nix";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Ident import))))
        (args (((desc (Path_lit (parts ((Lit ./lib.nix)))))))))))
    |}];
  test "./foo + ./bar";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Path_lit (parts ((Lit ./foo)))))))
        (op Plus)
        (rhs ((desc (Path_lit (parts ((Lit ./bar))))))))))
    |}];
  test "<nixpkgs>";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Ident __findFile))))
        (args (((desc (Ident __nixPath))) ((desc (Lit (String nixpkgs)))))))))
    |}];
  test "<nixpkgs/lib>";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Ident __findFile))))
        (args (((desc (Ident __nixPath))) ((desc (Lit (String nixpkgs/lib)))))))))
    |}];
  test "[ ./a /b ]";
  [%expect
    {|
    ((
      desc (
        List (
          ((desc (Path_lit (parts ((Lit ./a))))))
          ((desc (Path_lit (parts ((Lit /b))))))))))
    |}];
  test_fails "./foo/";
  [%expect {| ("Line 1, characters 6-6:\nError: path has a trailing slash\n") |}]
;;

let%expect_test "path interpolation" =
  test "./foo/${x}";
  [%expect {| ((desc (Path_lit (parts ((Lit ./foo/) (Interp ((desc (Ident x))))))))) |}];
  test "./${x}";
  [%expect {| ((desc (Path_lit (parts ((Lit ./) (Interp ((desc (Ident x))))))))) |}];
  test "/${x}";
  [%expect {| ((desc (Path_lit (parts ((Lit /) (Interp ((desc (Ident x))))))))) |}];
  test "foo/${x}";
  [%expect {| ((desc (Path_lit (parts ((Lit foo/) (Interp ((desc (Ident x))))))))) |}];
  test "./foo/bar/${x}.nix";
  [%expect
    {|
    ((
      desc (
        Path_lit (parts ((Lit ./foo/bar/) (Interp ((desc (Ident x)))) (Lit .nix))))))
    |}];
  test "./foo${x}bar/baz";
  [%expect
    {|
    ((
      desc (
        Path_lit (parts ((Lit ./foo) (Interp ((desc (Ident x)))) (Lit bar/baz))))))
    |}];
  test "./a/${x}/${y}.nix";
  [%expect
    {|
    ((
      desc (
        Path_lit (
          parts (
            (Lit ./a/)
            (Interp ((desc (Ident x))))
            (Lit /)
            (Interp ((desc (Ident y))))
            (Lit .nix))))))
    |}];
  test "./${ {a = ./b/${c};}.a }/d";
  [%expect
    {|
    ((
      desc (
        Path_lit (
          parts (
            (Lit ./)
            (Interp ((
              desc (
                Select
                (source ((
                  desc (
                    Attrset (
                      (attrs ((
                        Plain (
                          ((Ident_attr a))
                          ((
                            desc (
                              Path_lit (
                                parts ((Lit ./b/) (Interp ((desc (Ident c)))))))))))))
                      (recursive false))))))
                (path ((Ident_attr a)))
                (default ())))))
            (Lit /d))))))
    |}];
  test "[ ./a/${x} ./b ]";
  [%expect
    {|
    ((
      desc (
        List (
          ((desc (Path_lit (parts ((Lit ./a/) (Interp ((desc (Ident x)))))))))
          ((desc (Path_lit (parts ((Lit ./b))))))))))
    |}];
  test "import ./a/${x} { }";
  [%expect
    {|
    ((
      desc (
        Apply
        (func ((desc (Ident import))))
        (args (
          ((desc (Path_lit (parts ((Lit ./a/) (Interp ((desc (Ident x)))))))))
          ((desc (Attrset ((attrs ()) (recursive false))))))))))
    |}];
  test "./foo/${x}+./bar";
  [%expect
    {|
    ((
      desc (
        Path_lit (parts ((Lit ./foo/) (Interp ((desc (Ident x)))) (Lit +./bar))))))
    |}];
  test "let a = ./a; b = ./b/${x}; in a";
  [%expect
    {|
    ((
      desc (
        Let
        (bindings (
          (Plain (((Ident_attr a)) ((desc (Path_lit (parts ((Lit ./a))))))))
          (Plain (
            ((Ident_attr b))
            ((desc (Path_lit (parts ((Lit ./b/) (Interp ((desc (Ident x)))))))))))))
        (body ((desc (Ident a)))))))
    |}]
;;

let%expect_test "comments" =
  test "# leading\n1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "1 # trailing, no newline";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "1 + # in the middle\n2";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Lit (Integer 1)))))
        (op Plus)
        (rhs ((desc (Lit (Integer 2))))))))
    |}];
  test "# one\n# two\n1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "{ a = 1; # after a binding\n  b = 2; }";
  [%expect
    {|
    ((
      desc (
        Attrset (
          (attrs (
            (Plain (((Ident_attr a)) ((desc (Lit (Integer 1))))))
            (Plain (((Ident_attr b)) ((desc (Lit (Integer 2))))))))
          (recursive false)))))
    |}];
  test {|"a # not a comment"|};
  [%expect {| ((desc (String_lit (parts ((Lit "a # not a comment")))))) |}];
  test "\"${ # inside an interpolation\n x }\"";
  [%expect {| ((desc (String_lit (parts ((Interp ((desc (Ident x))))))))) |}];
  test "./foo# ends the path";
  [%expect {| ((desc (Path_lit (parts ((Lit ./foo)))))) |}]
;;

let%expect_test "operator precedence" =
  test "x + y == z + w";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((
          desc (
            Bin_op (lhs ((desc (Ident x)))) (op Plus) (rhs ((desc (Ident y))))))))
        (op Eq)
        (rhs ((
          desc (
            Bin_op (lhs ((desc (Ident z)))) (op Plus) (rhs ((desc (Ident w)))))))))))
    |}];
  test "!false && (true || false) -> true";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((
          desc (
            Bin_op
            (lhs ((desc (Not ((desc (Ident false)))))))
            (op And)
            (rhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident true))))
                (op Or)
                (rhs ((desc (Ident false))))))))))))
        (op Imply)
        (rhs ((desc (Ident true)))))))
    |}]
;;

let%expect_test "formals" =
  test "{ x, y ? 4, z, ... }: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default (((desc (Lit (Integer 4)))))))
              ((name z) (default ()))))
            (ellipsis true)
            (as_ ())))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "{ x, z }: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name z) (default ()))))
            (ellipsis false)
            (as_ ())))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "{ x, y, z, ... }: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default ()))
              ((name z) (default ()))))
            (ellipsis true)
            (as_ ())))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "foo @ { x, y ? 4, z, ... }: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default (((desc (Lit (Integer 4)))))))
              ((name z) (default ()))))
            (ellipsis true)
            (as_ (foo))))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "{ x, y ? 4, z, ... } @ foo: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default (((desc (Lit (Integer 4)))))))
              ((name z) (default ()))))
            (ellipsis true)
            (as_ (foo))))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "{ x, y ? 4, z } @ foo: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default (((desc (Lit (Integer 4)))))))
              ((name z) (default ()))))
            (ellipsis false)
            (as_ (foo))))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}];
  test "{ x, y ? 4, z, } @ foo: x + y + z";
  [%expect
    {|
    ((
      desc (
        Lam
        (args ((
          Formals (
            (formals (
              ((name x) (default ()))
              ((name y) (default (((desc (Lit (Integer 4)))))))
              ((name z) (default ()))))
            (ellipsis false)
            (as_ (foo))))))
        (body ((
          desc (
            Bin_op
            (lhs ((
              desc (
                Bin_op
                (lhs ((desc (Ident x))))
                (op Plus)
                (rhs ((desc (Ident y))))))))
            (op Plus)
            (rhs ((desc (Ident z)))))))))))
    |}]
;;

let%expect_test "NUL in strings" =
  let test_raises expr = require_does_raise (fun () -> Nox.Parser.parse_string expr) in
  test_raises "\"foo\000bar\"";
  [%expect
    {| ("Line 1, characters 4-5:\n1 | \"foo\000bar\"\n        ^\nError: input string cannot be represented as Nix string because it contains null bytes\n") |}];
  test_raises "\"foo\\\000bar\"";
  [%expect
    {| ("Line 1, characters 4-6:\n1 | \"foo\\\000bar\"\n        ^^\nError: input string cannot be represented as Nix string because it contains null bytes\n") |}];
  test_raises "\"${\"a\000\"}\"";
  [%expect
    {| ("Line 1, characters 5-6:\n1 | \"${\"a\000\"}\"\n         ^\nError: input string cannot be represented as Nix string because it contains null bytes\n") |}];
  (* [\0] isn't an escape for NUL: it's just a [0] *)
  test "\"foo\\0bar\"";
  [%expect {| ((desc (String_lit (parts ((Lit foo0bar)))))) |}]
;;

let%expect_test "indented strings" =
  test "''foo''";
  [%expect {| ((desc (String_lit (parts ((Lit foo)))))) |}];
  test "''''";
  [%expect {| ((desc (String_lit (parts ())))) |}];
  (* The common indentation is stripped, as are a blank first and last line *)
  test "''\n    foo\n      bar\n\n    baz\n  ''";
  [%expect {| ((desc (String_lit (parts ((Lit "foo\n  bar\n\nbaz\n")))))) |}];
  (* A first line that isn't blank counts towards the indentation *)
  test "''  foo\n    bar''";
  [%expect {| ((desc (String_lit (parts ((Lit "foo\n  bar")))))) |}];
  (* Tabs aren't indentation *)
  test "''\n  foo\n \tbar\n''";
  [%expect {| ((desc (String_lit (parts ((Lit " foo\n\tbar\n")))))) |}];
  test "''\n  foo ${bar} baz\n  ${quux}\n''";
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Lit "foo ")
            (Interp ((desc (Ident bar))))
            (Lit " baz\n")
            (Interp ((desc (Ident quux))))
            (Lit "\n"))))))
    |}];
  (* An interpolation ends the indentation of its line *)
  test "''\n  ${\"\"}  foo\n    bar\n''";
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts ((Interp ((desc (String_lit (parts ()))))) (Lit "  foo\n  bar\n"))))))
    |}];
  test "''\n  ${''\n    nested ${x}\n  ''}\n''";
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Interp ((
              desc (
                String_lit (
                  parts ((Lit "nested ") (Interp ((desc (Ident x)))) (Lit "\n")))))))
            (Lit "\n"))))))
    |}];
  (* Escapes *)
  test "'' ''' ''${x} ''\\n ''\\t ''\\x \\n ''";
  [%expect {| ((desc (String_lit (parts ((Lit "'' ${x} \n \t x \\n ")))))) |}];
  (* Escaped whitespace is neither indentation nor a line break *)
  test "''\n    foo''\\n''\\n  bar\n  ''\\n  ''";
  [%expect {| ((desc (String_lit (parts ((Lit "  foo\n\n  bar\n\n  ")))))) |}];
  test "'' 'x' $x $$ $${x} '${x}' $'x' $''";
  [%expect
    {|
    ((
      desc (
        String_lit (
          parts (
            (Lit "'x' $x $$ $${x} '")
            (Interp ((desc (Ident x))))
            (Lit "' $'x' $"))))))
    |}];
  test "''foo'' + ''bar''";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (String_lit (parts ((Lit foo)))))))
        (op Plus)
        (rhs ((desc (String_lit (parts ((Lit bar))))))))))
    |}];
  (* Identifiers can still start with a single quote *)
  test "'foo''";
  [%expect {| ((desc (Ident 'foo''))) |}];
  test_fails "''foo";
  [%expect {| ("Line 1, characters 5-5:\nError: Unterminated indented string\n") |}];
  test_fails "''foo\000bar''";
  [%expect
    {| ("Line 1, characters 5-6:\n1 | ''foo\000bar''\n         ^\nError: input string cannot be represented as Nix string because it contains null bytes\n") |}];
  (* Indented strings can't be attribute names *)
  test_fails "{ ''foo'' = 1; }";
  [%expect
    {| ("Line 1, characters 2-4:\n1 | { ''foo'' = 1; }\n      ^^\nError: [parser] unexpected token\n") |}];
  (* Positions after a multi-line indented string *)
  test_fails "''\n  foo\n  bar\n'' ]";
  [%expect
    {| ("Line 4, characters 3-4:\n4 | '' ]\n       ^\nError: [parser] unexpected token\n") |}]
;;

let%expect_test "block comments" =
  test "/* foo */ 1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "1 /* foo */";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "1 /* foo\n bar\n */ + /**/ 2";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Lit (Integer 1)))))
        (op Plus)
        (rhs ((desc (Lit (Integer 2))))))))
    |}];
  test "/** doc comment **/ 1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  (* Block comments don't nest *)
  test "/* /* foo */ 1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test_fails "/* /* foo */ */ 1";
  [%expect
    {| ("Line 1, characters 13-14:\n1 | /* /* foo */ */ 1\n                 ^\nError: [parser] unexpected token\n") |}];
  test "/* # */ 1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  test "# /*\n1";
  [%expect {| ((desc (Lit (Integer 1)))) |}];
  (* Not a comment inside a string *)
  test {|"/* foo */"|};
  [%expect {| ((desc (String_lit (parts ((Lit "/* foo */")))))) |}];
  test "''/* foo */''";
  [%expect {| ((desc (String_lit (parts ((Lit "/* foo */")))))) |}];
  (* Paths and division are unaffected *)
  test "a/b /* foo */";
  [%expect {| ((desc (Path_lit (parts ((Lit a/b)))))) |}];
  test "1 / /* foo */ 2";
  [%expect
    {|
    ((
      desc (
        Bin_op
        (lhs ((desc (Lit (Integer 1)))))
        (op Div)
        (rhs ((desc (Lit (Integer 2))))))))
    |}];
  test_fails "1 /* foo";
  [%expect {| ("Line 1, characters 8-8:\nError: Unterminated block comment\n") |}];
  test_fails "1 /*/";
  [%expect {| ("Line 1, characters 5-5:\nError: Unterminated block comment\n") |}];
  (* Positions after a multi-line comment *)
  test_fails "/*\n\n*/ ]";
  [%expect
    {| ("Line 3, characters 3-4:\n3 | */ ]\n       ^\nError: [parser] unexpected token\n") |}]
;;

let%expect_test "error locations" =
  test_fails "1 +\n  ]";
  [%expect
    {| ("Line 2, characters 2-3:\n2 |   ]\n      ^\nError: [parser] unexpected token\n") |}];
  (* An empty location, at the end of the input *)
  test_fails "1 +";
  [%expect {| ("Line 1, characters 3-3:\nError: [parser] unexpected token\n") |}];
  (* A token that spans more than one line *)
  test_fails "{ ''\n  foo'' = 1; }";
  [%expect {| ("Lines 1-2, characters 2-0:\nError: [parser] unexpected token\n") |}]
;;

(* Print the location of every expression in [source], and the source text it covers,
   indented by depth *)
let test_locations ?file source =
  let open Nox.Ast in
  let rec go depth (e : expr) =
    let text =
      String.sub
        source
        ~pos:e.loc.start.pos_cnum
        ~len:(e.loc.end_.pos_cnum - e.loc.start.pos_cnum)
    in
    printf "%s%s %S\n" (String.make (2 * depth) ' ') (Nox.Location.to_string e.loc) text;
    let go = go (depth + 1) in
    let go_parts =
      Iarray.iter ~f:(function
        | (Lit _ : string_part) -> ()
        | Interp e -> go e)
    in
    let go_attr_path =
      Iarray.iter ~f:(function
        | Ident_attr _ -> ()
        | String_attr parts -> go_parts parts)
    in
    let go_bindings =
      Iarray.iter ~f:(function
        | (Plain (path, e) : binding) ->
          go_attr_path path;
          go e
        | Inherit attrs -> go_attr_path attrs
        | Inherit_from { from; attrs } ->
          go from;
          go_attr_path attrs)
    in
    match e.desc with
    | Lit _ | Ident _ -> ()
    | String_lit { parts } | Path_lit { parts } -> go_parts parts
    | Bin_op { lhs; op = _; rhs } ->
      go lhs;
      go rhs
    | Has_attr { scrutinee; attr_path } ->
      go scrutinee;
      go_attr_path attr_path
    | Not e | Negate e -> go e
    | If { cond; then_; else_ } ->
      go cond;
      go then_;
      go else_
    | Apply { func; args } ->
      go func;
      Iarray.iter args ~f:go
    | Let { bindings; body } ->
      go_bindings bindings;
      go body
    | Lam { args; body } ->
      Iarray.iter args ~f:(function
        | (Plain _ : argument) -> ()
        | Formals { formals; _ } ->
          Iarray.iter formals ~f:(fun { name = _; default } -> Or_null.iter default ~f:go));
      go body
    | List es -> Iarray.iter es ~f:go
    | Attrset { attrs; recursive = _ } -> go_bindings attrs
    | Select { source; path; default } ->
      go source;
      go_attr_path path;
      Or_null.iter default ~f:go
    | With { attrs; body } | Assert { cond = attrs; body } ->
      go attrs;
      go body
  in
  go 0 (Nox.Parser.parse_string ?file source)
;;

let%expect_test "locations" =
  test_locations "1 + 2 * foo";
  [%expect
    {|
    1:0-1:11 "1 + 2 * foo"
      1:0-1:1 "1"
      1:4-1:11 "2 * foo"
        1:4-1:5 "2"
        1:8-1:11 "foo"
    |}];
  test_locations "f (x.y or 3) [ (!a) ] { b = -c; inherit (d) e; }";
  [%expect
    {|
    1:0-1:48 "f (x.y or 3) [ (!a) ] { b = -c; inherit (d) e; }"
      1:0-1:1 "f"
      1:3-1:11 "x.y or 3"
        1:3-1:4 "x"
        1:10-1:11 "3"
      1:13-1:21 "[ (!a) ]"
        1:16-1:18 "!a"
          1:17-1:18 "a"
      1:22-1:48 "{ b = -c; inherit (d) e; }"
        1:28-1:30 "-c"
          1:29-1:30 "c"
        1:41-1:42 "d"
    |}];
  test_locations "let\n  x = if a then b else c;\nin\n  x ? \"${y}\"";
  [%expect
    {|
    1:0-4:12 "let\n  x = if a then b else c;\nin\n  x ? \"${y}\""
      2:6-2:24 "if a then b else c"
        2:9-2:10 "a"
        2:16-2:17 "b"
        2:23-2:24 "c"
      4:2-4:12 "x ? \"${y}\""
        4:2-4:3 "x"
        4:9-4:10 "y"
    |}];
  test_locations "{ a ? 1 }: b: assert a; with b; ''\n  ${a}\n''";
  [%expect
    {|
    1:0-3:2 "{ a ? 1 }: b: assert a; with b; ''\n  ${a}\n''"
      1:6-1:7 "1"
      1:14-3:2 "assert a; with b; ''\n  ${a}\n''"
        1:21-1:22 "a"
        1:24-3:2 "with b; ''\n  ${a}\n''"
          1:29-1:30 "b"
          1:32-3:2 "''\n  ${a}\n''"
            2:4-2:5 "a"
    |}];
  test_locations "<nixpkgs> ./foo/${bar}";
  [%expect
    {|
    1:0-1:22 "<nixpkgs> ./foo/${bar}"
      1:0-1:9 "<nixpkgs>"
        1:0-1:9 "<nixpkgs>"
        1:0-1:9 "<nixpkgs>"
        1:0-1:9 "<nixpkgs>"
      1:10-1:22 "./foo/${bar}"
        1:18-1:21 "bar"
    |}]
;;

let%expect_test "locations in a file" =
  test_locations ~file:(File_path.Absolute.of_string "/foo/bar.nix") "x: x + 1";
  [%expect
    {|
    /foo/bar.nix:1:0-1:8 "x: x + 1"
      /foo/bar.nix:1:3-1:8 "x + 1"
        /foo/bar.nix:1:3-1:4 "x"
        /foo/bar.nix:1:7-1:8 "1"
    |}]
;;
