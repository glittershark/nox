open! Core
module Unix = Core_unix
open! Expect_test_helpers_core

let par = Parallel.sequential

let test_eval ?(force = false) ?(print = false) expr =
  let res = Nox.eval par { desc = expr } in
  let res = if force then Nox.Value.deep_force par res else res in
  if print
  then print_endline (Nox.Value.to_string par res)
  else print_s [%sexp (res : Nox.Value.t)]
;;

let%expect_test "literal integer" =
  test_eval (Lit (Integer 1));
  [%expect {| (Integer 1) |}]
;;

let test_parse_and_eval ?force ?print expr_string =
  let expr = Nox.Parser.parse_string expr_string in
  test_eval ?force ?print expr.desc
;;

let%expect_test "literal integer, parsed" =
  test_parse_and_eval "1";
  [%expect {| (Integer 1) |}]
;;

let%expect_test "literal integer, parsed" =
  test_parse_and_eval "1";
  [%expect {| (Integer 1) |}]
;;

let%expect_test "set with nested attrs" =
  test_parse_and_eval "{x.y = 4;}";
  [%expect {| (Attrs ((attrs ((x (Attrs ((attrs ((y (Thunk <thunk>))))))))))) |}]
;;

let%expect_test "attr selection" =
  test_parse_and_eval ~print:true ~force:true "let m = { x.y = 4; }; in [ m m.x m.x.y ]";
  [%expect {| [  { x = { y = 4; }; } { y = 4; } 4 ] |}]
;;

let%expect_test "string interpolation" =
  test_parse_and_eval
    ~print:true
    ~force:true
    {|
    let x = "seven"; in
    "four plus three is ${x}"
    |};
  [%expect {| "four plus three is seven" |}]
;;

module%test Lang_tests = struct
  let%expect_test "lang tests" =
    let dir = Unix.opendir "lang" in
    while
      match Unix.readdir_opt dir with
      | None -> false
      | Some file when String.is_suffix file ~suffix:".nix" ->
        let path = "lang" ^/ file in
        let expectation =
          if String.is_substring path ~substring:"skip"
          then `Skip
          else if String.is_substring path ~substring:"okay"
          then `Okay
          else if String.is_substring path ~substring:"fail"
          then `Fail
          else `None
        in
        let result =
          lazy
            (Or_error.try_with (fun () ->
               path |> Nox.Parser.parse_file |> Nox.eval par |> Nox.Value.deep_force par))
        in
        (match expectation with
         | `Skip ->
           print_cr
             ~cr:CR_soon
             ~hide_positions:true
             ~hide_paths:true
             [%message "Skipped test" (file : string)];
           true
         | `Okay ->
           (match force result with
            | Ok _ -> ()
            | Error err ->
              print_cr
                ~hide_positions:true
                ~hide_paths:true
                [%message "Unexpected error" (path : Filename.t) (err : Error.t)]);
           true
         | `Fail ->
           (match force result with
            | Error _ -> ()
            | Ok value ->
              print_cr
                ~hide_positions:true
                ~hide_paths:true
                [%message "Unexpected ok" (path : Filename.t) (value : Nox.Value.t)]);
           true
         | `None -> false)
      | _ -> true
    do
      ()
    done;
    [%expect
      {|
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-infinite-recursion-lambda.skip.nix))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-string-nul-1.nix)
        (value (String "foo\000bar")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-abs-path-default.nix)
        (err (
          "File \"eval-okay-abs-path-default.nix\", line LINE, characters C1-C2:\n1 | # Test: By default, absolute path literals are allowed\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-abs-path-warn.nix)
        (err (
          "\nFile \"eval-okay-abs-path-warn.nix\", line LINE, characters C1-C2:\n1 | foo\n    ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-any-all.nix)
        (err (
          "\nFile \"eval-okay-any-all.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-arithmetic.nix)
        (err (
          "\nFile \"eval-okay-arithmetic.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrnames.nix)
        (err (
          "\nFile \"eval-okay-attrnames.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs.nix)
        (err (
          "\nFile \"eval-okay-attrs.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs2.nix)
        (err (
          "\nFile \"eval-okay-attrs2.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs3.nix)
        (err (
          "\nFile \"eval-okay-attrs3.nix\", line LINE, characters C1-C2:\n17 |   \"foo ${toString config.services.sshd.port} ${toString config.services.httpd.port} ${config.hostName}\"\n                             ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs4.nix)
        (err (
          "\nFile \"eval-okay-attrs4.nix\", line LINE, characters C1-C2:\n12 |   (as ? x)\n           ^\nError: [lexer] unexpected character: '?\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs5.nix)
        (err (
          "\nFile \"eval-okay-attrs5.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs6.nix)
        (err (Failure "Interpolated attribute names are not yet supported")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-autoargs.nix)
        (err (
          "\nFile \"eval-okay-autoargs.nix\", line LINE, characters C1-C2:\n8 |   xyzzy2 ? xyzzy, # mutually recursive args\n             ^\nError: [lexer] unexpected character: '?\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-backslash-newline-2.nix)
        (err (
          "\nFile \"eval-okay-backslash-newline-2.nix\", line LINE, characters C1-C2:\n1 | ''a''\\\n    ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-baseNameOf.nix)
        (err (
          "\nFile \"eval-okay-baseNameOf.nix\", line LINE, characters C1-C2:\n1 | assert baseNameOf \"\" == \"\";\n                         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-break.nix)
        (err (
          "\nFile \"eval-okay-break.nix\", line LINE, characters C1-C2:\n1 | builtins.break (1 + 2)\n                   ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-add.nix)
        (err (
          "\nFile \"eval-okay-builtins-add.nix\", line LINE, characters C1-C2:\n2 |   (builtins.add 2 3)\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-dirOf.nix)
        (err (
          "\nFile \"eval-okay-builtins-dirOf.nix\", line LINE, characters C1-C2:\n17 |   pathRoot = dirOf .;\n                        ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins.nix)
        (err (
          "\nFile \"eval-okay-builtins.nix\", line LINE, characters C1-C2:\n1 | assert builtins ? currentSystem;\n                    ^\nError: [lexer] unexpected character: '?\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-callable-attrs.nix)
        (err (
          "\nFile \"eval-okay-callable-attrs.nix\", line LINE, characters C1-C2:\n3 |     __functor = self: x: self.foo && x;\n        ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-catattrs.nix)
        (err (
          "\nFile \"eval-okay-catattrs.nix\", line LINE, characters C1-C2:\n1 | builtins.catAttrs \"a\" [\n                      ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-closure.nix)
        (err (
          "\nFile \"eval-okay-closure.nix\", line LINE, characters C1-C2:\n3 |   closure = builtins.genericClosure {\n                                        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-comments.nix)
        (err (
          "\nFile \"eval-okay-comments.nix\", line LINE, characters C1-C2:\n1 | # A simple comment\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-concat.nix)
        (err (
          "\nFile \"eval-okay-concat.nix\", line LINE, characters C1-C2:\n6 | ++ [\n     ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-concatmap.nix)
        (err (
          "\nFile \"eval-okay-concatmap.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-concatstringssep.nix)
        (err (
          "\nFile \"eval-okay-concatstringssep.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context-introspection.nix)
        (err (
          "\nFile \"eval-okay-context-introspection.nix\", line LINE, characters C1-C2:\n12 |   path = \"${eval-okay-context-introspection.nix}\";\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context.nix)
        (err (
          "\nFile \"eval-okay-context.nix\", line LINE, characters C1-C2:\n2 |   s = \"foo ${builtins.substring 33 100 (baseNameOf \"${eval-okay-context.nix}\")} bar\";\n                                    ^^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-convertHash.nix)
        (err (
          "\nFile \"eval-okay-convertHash.nix\", line LINE, characters C1-C2:\n16 |   hashesBase16 = import eval-okay-hashstring.exp;\n                              ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-curpos.nix)
        (err (
          "\nFile \"eval-okay-curpos.nix\", line LINE, characters C1-C2:\n1 | # Bla\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deepseq.nix)
        (err (
          "\nFile \"eval-okay-deepseq.nix\", line LINE, characters C1-C2:\n1 | builtins.deepSeq (\n                     ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with-inherit.nix)
        (err (
          "\nFile \"eval-okay-delayed-with-inherit.nix\", line LINE, characters C1-C2:\n2 |   pkgs_ = with pkgs; {\n                         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with.nix)
        (err (
          "\nFile \"eval-okay-delayed-with.nix\", line LINE, characters C1-C2:\n3 |   pkgs_ = with pkgs; {\n                         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deprecate-cursed-or.nix)
        (err (
          "\nFile \"eval-okay-deprecate-cursed-or.nix\", line LINE, characters C1-C2:\n2 |   # These are cursed and should warn\n      ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-derivation-legacy.nix)
        (err (
          "\nFile \"eval-okay-derivation-legacy.nix\", line LINE, characters C1-C2:\n1 | (builtins.derivationStrict {\n                               ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotdotslash-abs-fatal.nix)
        (err (
          "\nFile \"eval-okay-dotdotslash-abs-fatal.nix\", line LINE, characters C1-C2:\n1 | # Test: ../ relative paths work even when absolute paths are fatal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotdotslash-path-fatal.nix)
        (err (
          "\nFile \"eval-okay-dotdotslash-path-fatal.nix\", line LINE, characters C1-C2:\n1 | # Test: ../ paths are not affected by lint-short-path-literals=fatal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotslash-abs-fatal.nix)
        (err (
          "\nFile \"eval-okay-dotslash-abs-fatal.nix\", line LINE, characters C1-C2:\n1 | # Test: ./ relative paths work even when absolute paths are fatal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotslash-path-fatal.nix)
        (err (
          "\nFile \"eval-okay-dotslash-path-fatal.nix\", line LINE, characters C1-C2:\n1 | # Test: ./ paths are not affected by lint-short-path-literals=fatal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs-2.nix)
        (err (Failure "Interpolated attribute names are not yet supported")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs-3.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs-3.nix\", line LINE, characters C1-C2:\n1 | # dynamic attrs are not generally allowed in `let`, and inherit, but they are if they only contain a string\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs-bare.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs-bare.nix\", line LINE, characters C1-C2:\n7 |   hasAttrs = { a.b = null; } ? ${aString}.b;\n                                 ^\nError: [lexer] unexpected character: '?\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs.nix\", line LINE, characters C1-C2:\n7 |   hasAttrs = { a.b = null; } ? \"${aString}\".b;\n                                 ^\nError: [lexer] unexpected character: '?\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-elem.nix)
        (err (
          "\nFile \"eval-okay-elem.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-empty-args.nix)
        (err (
          "\nFile \"eval-okay-empty-args.nix\", line LINE, characters C1-C2:\n1 | ({ }: { x, y }: \"${x}${y}\") { } {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-eq-derivations.nix)
        (err (
          "\nFile \"eval-okay-eq-derivations.nix\", line LINE, characters C1-C2:\n19 |     // {\n         ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-eq.nix)
        (err (
          "\nFile \"eval-okay-eq.nix\", line LINE, characters C1-C2:\n7 | ] == [\n      ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-attrset-distinct-similar.nix)
        (err (
          "\nFile \"eval-okay-equal-function-attrset-distinct-similar.nix\", line LINE, characters C1-C2:\n1 | # Distinct but not identical functions in attribute set compare as unequal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-attrset-identical.nix)
        (err (
          "\nFile \"eval-okay-equal-function-attrset-identical.nix\", line LINE, characters C1-C2:\n1 | # Function comparison in attribute set uses value identity optimization\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-direct-distinct-similar.nix)
        (err (
          "\nFile \"eval-okay-equal-function-direct-distinct-similar.nix\", line LINE, characters C1-C2:\n1 | # Direct comparison of distinct but not identical functions returns false\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-direct-identical.nix)
        (err (
          "\nFile \"eval-okay-equal-function-direct-identical.nix\", line LINE, characters C1-C2:\n1 | # Direct comparison of identical function returns false\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-list-distinct-similar.nix)
        (err (
          "\nFile \"eval-okay-equal-function-list-distinct-similar.nix\", line LINE, characters C1-C2:\n1 | # Distinct but not identical functions in list compare as unequal\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-equal-function-list-identical.nix)
        (err (
          "\nFile \"eval-okay-equal-function-list-identical.nix\", line LINE, characters C1-C2:\n1 | # Function comparison in list uses value identity optimization\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-filter.nix)
        (err (
          "\nFile \"eval-okay-filter.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flake-ref-to-string.nix)
        (err (
          "\nFile \"eval-okay-flake-ref-to-string.nix\", line LINE, characters C1-C2:\n1 | builtins.flakeRefToString {\n                              ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flatten.nix)
        (err (
          "\nFile \"eval-okay-flatten.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-float.nix)
        (err (
          "\nFile \"eval-okay-float.nix\", line LINE, characters C1-C2:\n3 |   (builtins.add (0.5 + 0.5) (2.0 + 0.5))\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-floor-ceil.nix)
        (err (
          "\nFile \"eval-okay-floor-ceil.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-elements.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict-lazy-elements.nix\", line LINE, characters C1-C2:\n1 | # Tests that the rhs argument of op is not forced unconditionally\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-initial-accumulator.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict-lazy-initial-accumulator.nix\", line LINE, characters C1-C2:\n1 | # Checks that the nul value for the accumulator is not forced unconditionally.\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML-timestamps.nix)
        (err (
          "\nFile \"eval-okay-fromTOML-timestamps.nix\", line LINE, characters C1-C2:\n1 | builtins.fromTOML ''\n                      ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML.nix)
        (err (
          "\nFile \"eval-okay-fromTOML.nix\", line LINE, characters C1-C2:\n3 |   (builtins.fromTOML ''\n                         ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson-escapes.nix)
        (err (
          "\nFile \"eval-okay-fromjson-escapes.nix\", line LINE, characters C1-C2:\n1 | # This string contains all supported escapes in a JSON string, per json.org\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson.nix)
        (err (
          "\nFile \"eval-okay-fromjson.nix\", line LINE, characters C1-C2:\n1 | builtins.fromJSON ''\n                      ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-functionargs.nix)
        (err (
          "\nFile \"eval-okay-functionargs.nix\", line LINE, characters C1-C2:\n4 |     { }:\n           ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-functionargs.nix)
        (err (
          "\nFile \"eval-okay-getattrpos-functionargs.nix\", line LINE, characters C1-C2:\n2 |   fun = { foo }: { };\n                  ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-undefined.nix)
        (err (
          "\nFile \"eval-okay-getattrpos-undefined.nix\", line LINE, characters C1-C2:\n1 | builtins.unsafeGetAttrPos \"abort\" builtins\n                              ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos.nix)
        (err (
          "\nFile \"eval-okay-getattrpos.nix\", line LINE, characters C1-C2:\n5 |   pos = builtins.unsafeGetAttrPos \"foo\" as;\n                                      ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getenv.nix)
        (err (
          "\nFile \"eval-okay-getenv.nix\", line LINE, characters C1-C2:\n1 | builtins.getEnv \"TEST_VAR\" + (if builtins.getEnv \"NO_SUCH_VAR\" == \"\" then \"bar\" else \"bla\")\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-groupBy.nix)
        (err (
          "\nFile \"eval-okay-groupBy.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashfile.nix)
        (err (
          "\nFile \"eval-okay-hashfile.nix\", line LINE, characters C1-C2:\n3 |     data\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashstring.nix)
        (err (
          "\nFile \"eval-okay-hashstring.nix\", line LINE, characters C1-C2:\n8 | builtins.concatLists (\n                         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-home-path-warn.nix)
        (err (
          "\nFile \"eval-okay-home-path-warn.nix\", line LINE, characters C1-C2:\n1 | builtins.isPath ~foo\n                    ^\nError: [lexer] unexpected character: '~\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-if.nix)
        (err (
          "\nFile \"eval-okay-if.nix\", line LINE, characters C1-C2:\n1 | if \"foo\" != \"f\" + \"oo\" then\n             ^\nError: [lexer] unexpected character: '!\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-import.nix)
        (err (
          "\nFile \"eval-okay-import.nix\", line LINE, characters C1-C2:\n6 |     scopedImport = attrs: fn: scopedImport (overrides // attrs) fn;\n                                                          ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-ind-string.nix)
        (err (
          "\nFile \"eval-okay-ind-string.nix\", line LINE, characters C1-C2:\n3 |   s1 = ''\n           ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-attr-pos.nix)
        (err (
          "\nFile \"eval-okay-inherit-attr-pos.nix\", line LINE, characters C1-C2:\n4 |   y = { inherit d x; };\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-from.nix)
        (err (
          "\nFile \"eval-okay-inherit-from.nix\", line LINE, characters C1-C2:\n3 |     (builtins.trace \"used\" {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-intersectAttrs.nix)
        (err (
          "\nFile \"eval-okay-intersectAttrs.nix\", line LINE, characters C1-C2:\n31 |     inherit (alphabet)\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-let.nix)
        (err (
          "\nFile \"eval-okay-let.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-list.nix)
        (err (
          "\nFile \"eval-okay-list.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-listtoattrs.nix)
        (err (
          "\nFile \"eval-okay-listtoattrs.nix\", line LINE, characters C1-C2:\n1 | # this test shows how to use listToAttrs and that evaluation is still lazy (throw isn't called)\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-logic.nix)
        (err (
          "\nFile \"eval-okay-logic.nix\", line LINE, characters C1-C2:\n1 | assert !false && (true || false) -> true;\n           ^\nError: [lexer] unexpected character: '!\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-map.nix)
        (err (
          "\nFile \"eval-okay-map.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-mapattrs.nix)
        (err (
          "\nFile \"eval-okay-mapattrs.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-merge-dynamic-attrs.nix)
        (err (Failure "Interpolated attribute names are not yet supported")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-nested-with.nix)
        (err (
          "\nFile \"eval-okay-nested-with.nix\", line LINE, characters C1-C2:\n1 | with { x = 1; }; with { x = 2; }; x\n                   ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-new-let.nix)
        (err (
          "\nFile \"eval-okay-new-let.nix\", line LINE, characters C1-C2:\n9 |       body = 1; # compat test\n                    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-null-dynamic-attrs.nix)
        (err (
          "\nFile \"eval-okay-null-dynamic-attrs.nix\", line LINE, characters C1-C2:\n1 | { ${null} = true; } == { }\n      ^\nError: [lexer] unexpected character: '$\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-overrides.nix)
        (err (
          "\nFile \"eval-okay-overrides.nix\", line LINE, characters C1-C2:\n10 |   __overrides = overrides;\n       ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-parse-flake-ref.nix)
        (err (
          "\nFile \"eval-okay-parse-flake-ref.nix\", line LINE, characters C1-C2:\n1 | builtins.parseFlakeRef \"github:23.05?dir=lib\"\n                           ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-partition.nix)
        (err (
          "\nFile \"eval-okay-partition.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path-string-interpolation.nix)
        (err (
          "\nFile \"eval-okay-path-string-interpolation.nix\", line LINE, characters C1-C2:\n5 |   simple = ./${foo};\n               ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path.nix)
        (err (
          "\nFile \"eval-okay-path.nix\", line LINE, characters C1-C2:\n2 |   # NAR hash of directory with filter\n      ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-pathexists.nix)
        (err (
          "\nFile \"eval-okay-pathexists.nix\", line LINE, characters C1-C2:\n1 | builtins.pathExists (lib.nix)\n                        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-patterns.nix)
        (err (
          "\nFile \"eval-okay-patterns.nix\", line LINE, characters C1-C2:\n4 |     args@{\n            ^\nError: [lexer] unexpected character: '@\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-print.nix)
        (err (
          "\nFile \"eval-okay-print.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir-symlinked-directory.nix)
        (err (
          "\nFile \"eval-okay-readDir-symlinked-directory.nix\", line LINE, characters C1-C2:\n1 | builtins.readDir ldir\n                      ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir.nix)
        (err (
          "\nFile \"eval-okay-readDir.nix\", line LINE, characters C1-C2:\n1 | builtins.readDir readDir\n                      ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readFileType.nix)
        (err (
          "\nFile \"eval-okay-readFileType.nix\", line LINE, characters C1-C2:\n2 |   bar = builtins.readFileType bar;\n                                   ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readfile.nix)
        (err (
          "\nFile \"eval-okay-readfile.nix\", line LINE, characters C1-C2:\n1 | builtins.readFile eval-okay-readfile.nix\n                       ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-redefine-builtin.nix)
        (err (
          "\nFile \"eval-okay-redefine-builtin.nix\", line LINE, characters C1-C2:\n4 | (builtins.tryEval <foobaz>).success\n                      ^\nError: [lexer] unexpected character: '<\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match.nix)
        (err (
          "\nFile \"eval-okay-regex-match.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match2.nix)
        (err (
          "\nFile \"eval-okay-regex-match2.nix\", line LINE, characters C1-C2:\n1 | # Derived from nixpkgs f870c6ccc8951fc48aeb293cf3e98ade6ac42668 by instrumenting\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-split.nix)
        (err (
          "\nFile \"eval-okay-regex-split.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regression-20220122.nix)
        (err (
          "\nFile \"eval-okay-regression-20220122.nix\", line LINE, characters C1-C2:\n1 | ((_: _) 1) + ((__: __) 2)\n      ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regression-20220125.nix)
        (err (
          "\nFile \"eval-okay-regression-20220125.nix\", line LINE, characters C1-C2:\n1 | ((__curPosFoo: __curPosFoo) 1) + ((__curPosBar: __curPosBar) 2)\n      ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regrettable-rec-attrset-merge.nix)
        (err (
          "\nFile \"eval-okay-regrettable-rec-attrset-merge.nix\", line LINE, characters C1-C2:\n1 | # This is for backwards compatibility, not because we like it.\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-remove.nix)
        (err (
          "\nFile \"eval-okay-remove.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-repeated-empty-attrs.nix)
        (err (
          "\nFile \"eval-okay-repeated-empty-attrs.nix\", line LINE, characters C1-C2:\n1 | # Tests that empty attribute sets are not printed as `\194\171repeated\194\187`.\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-replacestrings.nix)
        (err (
          "\nFile \"eval-okay-replacestrings.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-1.nix)
        (err (
          "\nFile \"eval-okay-scope-1.nix\", line LINE, characters C1-C2:\n3 |     { x }:\n            ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-2.nix)
        (err (
          "\nFile \"eval-okay-scope-2.nix\", line LINE, characters C1-C2:\n4 |     { x }:\n            ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-3.nix)
        (err (
          "\nFile \"eval-okay-scope-3.nix\", line LINE, characters C1-C2:\n4 |     { x }:\n            ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-4.nix)
        (err (
          "\nFile \"eval-okay-scope-4.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-6.nix)
        (err (
          "\nFile \"eval-okay-scope-6.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-scope-7.nix)
        (err (
          "\nFile \"eval-okay-scope-7.nix\", line LINE, characters C1-C2:\n2 |   inherit (x) y;\n              ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-search-path.nix)
        (err (
          "\nFile \"eval-okay-search-path.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-seq.nix)
        (err (
          "\nFile \"eval-okay-seq.nix\", line LINE, characters C1-C2:\n1 | builtins.seq 1 2\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-short-path-literal-warn.nix)
        (err (
          "\nFile \"eval-okay-short-path-literal-warn.nix\", line LINE, characters C1-C2:\n1 | subdir\n        ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-short-path-variation.nix)
        (err (
          "\nFile \"eval-okay-short-path-variation.nix\", line LINE, characters C1-C2:\n1 | # Test: Different short path literals should produce warnings\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-sort.nix)
        (err (
          "\nFile \"eval-okay-sort.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-splitversion.nix)
        (err (
          "\nFile \"eval-okay-splitversion.nix\", line LINE, characters C1-C2:\n1 | builtins.splitVersion \"1.2.3\"\n                          ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-string.nix)
        (err (
          "\nFile \"eval-okay-string.nix\", line LINE, characters C1-C2:\n3 | + toString (b + d)\n                ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-strings-as-attrs-names.nix)
        (err (
          "\nFile \"eval-okay-strings-as-attrs-names.nix\", line LINE, characters C1-C2:\n8 |   t1 = builtins.getAttr \"key 1\" attr;\n                            ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring-context.nix)
        (err (
          "\nFile \"eval-okay-substring-context.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring.nix)
        (err (
          "\nFile \"eval-okay-substring.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-symlink-resolution.nix)
        (err (
          "\nFile \"eval-okay-symlink-resolution.nix\", line LINE, characters C1-C2:\n1 | import overlay.nix\n                             ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tail-call-1.nix)
        (err (
          "\nFile \"eval-okay-tail-call-1.nix\", line LINE, characters C1-C2:\n2 |   f = n: if n == 100000 then n else f (n + 1);\n                  ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toJSON-peel.nix)
        (err (
          "\nFile \"eval-okay-toJSON-peel.nix\", line LINE, characters C1-C2:\n1 | # Characterise `builtins.toJSON`'s peeling of `__toString` and `outPath` attrs\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toString-peel.nix)
        (err (
          "\nFile \"eval-okay-toString-peel.nix\", line LINE, characters C1-C2:\n1 | \"${{ __toString = self: a.nix; }}\"\n         ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toString-returning-path.nix)
        (err (
          "\nFile \"eval-okay-toString-returning-path.nix\", line LINE, characters C1-C2:\n1 | toString { __toString = self: a.nix; }\n               ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tojson.nix)
        (err (
          "\nFile \"eval-okay-tojson.nix\", line LINE, characters C1-C2:\n1 | builtins.toJSON {\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml.nix)
        (err (
          "\nFile \"eval-okay-toxml.nix\", line LINE, characters C1-C2:\n1 | # Make sure the expected XML output is produced; in particular, make sure it\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml2.nix)
        (err (
          "\nFile \"eval-okay-toxml2.nix\", line LINE, characters C1-C2:\n1 | builtins.toXML [\n                   ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval-failed-thunk-reeval.nix)
        (err (
          "\nFile \"eval-okay-tryeval-failed-thunk-reeval.nix\", line LINE, characters C1-C2:\n1 | # Since Nix 2.34, errors are memoized\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval.nix)
        (err (
          "\nFile \"eval-okay-tryeval.nix\", line LINE, characters C1-C2:\n2 |   x = builtins.tryEval \"x\";\n                           ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-types.nix)
        (err (
          "\nFile \"eval-okay-types.nix\", line LINE, characters C1-C2:\n1 | with builtins;\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-default.nix)
        (err (
          "\nFile \"eval-okay-url-literal-default.nix\", line LINE, characters C1-C2:\n1 | # Test: By default (no flags), unquoted URL literals are accepted\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-quoted-fatal.nix)
        (err (
          "\nFile \"eval-okay-url-literal-quoted-fatal.nix\", line LINE, characters C1-C2:\n1 | # Test: Quoted URLs are always accepted even with fatal setting\n    ^\nError: [lexer] unexpected character: '#\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-warn.nix)
        (err (
          "\nFile \"eval-okay-url-literal-warn.nix\", line LINE, characters C1-C2:\n1 | http:/example.com\n         ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-versions.nix)
        (err (
          "\nFile \"eval-okay-versions.nix\", line LINE, characters C1-C2:\n10 |   lt = builtins.sub 0 1;\n                         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation.nix)
        (err (
          "\nFile \"eval-okay-warn-indentation.nix\", line LINE, characters C1-C2:\n1 | builtins.warn \"foo\\nbar\" null\n                  ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation2.nix)
        (err (
          "\nFile \"eval-okay-warn-indentation2.nix\", line LINE, characters C1-C2:\n1 | builtins.warn \"\\nfoo\\nbar\" null\n                  ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-with.nix)
        (err (
          "\nFile \"eval-okay-with.nix\", line LINE, characters C1-C2:\n1 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-xml.nix)
        (err (
          "\nFile \"eval-okay-xml.nix\", line LINE, characters C1-C2:\n15 |       z,\n            ^\nError: [lexer] unexpected character: ',\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-zipAttrsWith.nix)
        (err (
          "\nFile \"eval-okay-zipAttrsWith.nix\", line LINE, characters C1-C2:\n1 | with import lib.nix;\n                ^\nError: [parser] unexpected token\n")))
      |}]
  ;;
end
