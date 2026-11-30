open! Core
module Unix = Core_unix
open! Expect_test_helpers_core

let env = Nox.Env.create ~directory:(File_path.Absolute.of_string "/eval/directory")
let par = Parallel.sequential

let nix_eval expr =
  let process =
    Unix.create_process ~prog:"nix-instantiate" ~args:[ "--eval"; "--strict"; "-E"; expr ]
  in
  Unix.close process.stdin;
  let read fd =
    let ic = Unix.in_channel_of_descr fd in
    let s = In_channel.input_all ic in
    In_channel.close ic;
    s
  in
  let stdout = read process.stdout in
  let stderr = read process.stderr in
  match Unix.waitpid process.pid with
  | Ok () -> String.rstrip stdout
  | Error err ->
    raise_s
      [%message
        "nix-instantiate failed"
          (expr : string)
          (err : Unix.Exit_or_signal.error)
          (stderr : string)]
;;

let test_eval ?(force = true) ?(print = true) ?compare_against_nix expr =
  let res = Nox.eval ~env par { desc = expr } in
  let res = if force then Nox.Value.deep_force par res else res in
  let res_string = Nox.Value.to_string par res in
  if print then print_endline res_string else print_s [%sexp (res : Nox.Value.t)];
  match compare_against_nix with
  | None -> ()
  | Some expr_string ->
    let nix_res = nix_eval expr_string |> String.strip in
    require_equal
      ~if_false_then_print_s:(lazy [%message "Nix eval result did not match"])
      (module String)
      res_string
      nix_res
;;

let%expect_test "literal integer" =
  test_eval (Lit (Integer 1));
  [%expect {| 1 |}]
;;

let test_parse_and_eval ?force ?print ?(compare_against_nix = true) expr_string =
  let expr = Nox.Parser.parse_string expr_string in
  test_eval
    ?force
    ?print
    ?compare_against_nix:(Option.some_if compare_against_nix expr_string)
    expr.desc
;;

let%expect_test "literal integer, parsed" =
  test_parse_and_eval ~force:false ~print:false "1";
  [%expect {| (Integer 1) |}]
;;

let%expect_test "literal integer, parsed" =
  test_parse_and_eval ~force:false ~print:false "1";
  [%expect {| (Integer 1) |}]
;;

let%expect_test "set with nested attrs" =
  test_parse_and_eval ~force:false ~print:false "{x.y = 4;}";
  [%expect {| (Attrs ((attrs ((x (Attrs ((attrs ((y (Thunk (Integer 4)))))))))))) |}]
;;

let%expect_test "recursive attrsets" =
  test_parse_and_eval "rec {x = 4; y = x + 4;}.y";
  [%expect {| 8 |}];
  test_parse_and_eval
    {| let attrs = rec { x = { xx = 4; xy = y.yy + 4; };
                         y = { yy = 8; yx = x.xx + 7; };
                       };
       in [ attrs.x.xy attrs.y.yx ]
    |};
  [%expect {| [ 12 11 ] |}]
;;

let%expect_test "attr selection" =
  test_parse_and_eval
    ~compare_against_nix:false
    "let m = { x.y = 4; }; in [ m m.x m.x.y ]";
  [%expect {| [ { x = { y = 4; }; } { y = 4; } 4 ] |}]
;;

let%expect_test "string interpolation" =
  test_parse_and_eval {|
    let x = "seven"; in
    "four plus three is ${x}"
    |};
  [%expect {| "four plus three is seven" |}];
  require_does_not_raise ~cr:CR_soon (fun () ->
    test_parse_and_eval {|
    let x = ./foo; in
    "the path is: ${./foo}"
    |});
  [%expect
    {|
    (* CR-soon require-failed: test/test_eval.ml:LINE:COL.
       Do not 'X' this CR; instead make the required property true,
       which will make the CR disappear.  For more information, see
       [Expect_test_helpers_base.require]. *)
    ("unexpectedly raised" (Failure "TODO: import path"))
    |}]
;;

let%expect_test "paths" =
  test_parse_and_eval ~compare_against_nix:false "./foo";
  [%expect {| /eval/directory/foo |}];
  test_parse_and_eval ~compare_against_nix:false "../foo";
  [%expect {| /eval/foo |}]
;;

let%expect_test "with" =
  test_parse_and_eval
    {|
    let stuff = { seven = 7; four = 4; three = 3; }; in
    with stuff;
    four + three + seven
    |};
  [%expect {| 14 |}];
  test_parse_and_eval {| let a = 1; in with { a = 2; }; a |};
  [%expect {| 1 |}]
;;

let%expect_test "equal" =
  test_parse_and_eval "4 == 4";
  [%expect {| true |}];
  test_parse_and_eval "4 == 5";
  [%expect {| false |}];
  test_parse_and_eval "4 != 5";
  [%expect {| true |}];
  test_parse_and_eval "4 != 4";
  [%expect {| false |}];
  test_parse_and_eval {| "four" == "four" |};
  [%expect {| true |}];
  test_parse_and_eval {| "four" == "seven" |};
  [%expect {| false |}];
  test_parse_and_eval {| "four" != "seven" |};
  [%expect {| true |}]
;;

let%expect_test "&& and ||" =
  test_parse_and_eval "false && (throw 1)";
  [%expect {| false |}];
  test_parse_and_eval "true && false";
  [%expect {| false |}];
  test_parse_and_eval "false && true";
  [%expect {| false |}];
  test_parse_and_eval "true && true";
  [%expect {| true |}];
  test_parse_and_eval "true || (throw 1)";
  [%expect {| true |}];
  test_parse_and_eval "true || false";
  [%expect {| true |}]
;;

let%expect_test "inherit" =
  test_parse_and_eval {|
    let x = 4; in
    { inherit x; y = 7; }
  |};
  [%expect {| { x = 4; y = 7; } |}];
  test_parse_and_eval {|
    let x = 4; y = 9; in
    { inherit x y; z = 7; }
  |};
  [%expect {| { x = 4; y = 9; z = 7; } |}];
  test_parse_and_eval {|
    let x = 4; y = 9; in
    rec { inherit x y; z = y + 2; }
  |};
  [%expect {| { x = 4; y = 9; z = 11; } |}];
  test_parse_and_eval
    {|
    let x = 4; y = 9; in
    rec { inherit x y; z = { inherit y; x = x + 2; }; }
  |};
  [%expect {| { x = 4; y = 9; z = { x = 6; y = 9; }; } |}]
;;

let%expect_test "inherit (from)" =
  test_parse_and_eval
    {|
    let attrs = { x = 4; y = 8; }; in
    { inherit (attrs) x; y = 7; }
  |};
  [%expect {| { x = 4; y = 7; } |}];
  test_parse_and_eval
    {|
    let x = 4; y = 9; in
    let attrs = { x = 4; y = 8; }; in
    { inherit (attrs) x; inherit y; z = 7; }
  |};
  [%expect {| { x = 4; y = 9; z = 7; } |}];
  test_parse_and_eval
    {|
    let x = 4; y = 9; in
    let attrs = { x.foo = 4; y = 8; }; in
    { inherit (attrs.x) foo; inherit (attrs) y; z = 7; }
  |};
  [%expect {| { foo = 4; y = 8; z = 7; } |}];
  test_parse_and_eval
    {|
    let attrs = { x.foo = 4; y = 8; }; in
    { inherit (attrs) x y; z = 7; }
  |};
  [%expect {| { x = { foo = 4; }; y = 8; z = 7; } |}];
  test_parse_and_eval {|
    rec { inherit (z) x y; z = { x = 4; y = 8; }; }
  |};
  [%expect {| { x = 4; y = 8; z = { x = 4; y = 8; }; } |}]
;;

let%expect_test "formals" =
  test_parse_and_eval {|
    let f = { x, y }: x + y; in
    f { x = 1; y = 2; }
  |};
  [%expect {| 3 |}];
  test_parse_and_eval {| let y = 4; x = { a ? y }: a; in x {} |};
  [%expect {| 4 |}];
  test_parse_and_eval {| let y = throw "no"; x = { a ? y }: a; in x {a  = 4;}|};
  [%expect {| 4 |}];
  test_parse_and_eval {| let f = let y = 4; in { a ? y }: a; in f {}|};
  [%expect {| 4 |}];
  test_parse_and_eval
    {|
    let f = { x, y }: { z, w, }: x + y + z + w;
        g = f { x = 1; y = 2; };
    in
    g { z = 3; w = 4; }
  |};
  [%expect {| 10 |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| let f = { x, y }: x + y; in
         f { x = 2; y = 4; z = 8; }
  |});
  [%expect {| ("Function called with unexpected argument" z) |}];
  test_parse_and_eval
    {| let f = { x, y, ... }: x + y; in
       f { x = 2; y = 4; z = 8; } |};
  [%expect {| 6 |}]
;;

let%expect_test "over-application" =
  test_parse_and_eval {| let g = y: y + 1; f = x: g; in f 0 5 |};
  [%expect {| 6 |}];
  test_parse_and_eval {| let h = a: b: a + b; f = x: h; in f 0 1 2 |};
  [%expect {| 3 |}];
  test_parse_and_eval {| let g = { b }: b; f = { a }: g; in f { a = 1; } { b = 2; } |};
  [%expect {| 2 |}];
  (* over-application whose result is then under-applied *)
  test_parse_and_eval {| let h = a: b: c: a + b + c; f = x: h; in (f 0 1) 2 3 |};
  [%expect {| 6 |}]
;;

let%expect_test "under-application" =
  test_parse_and_eval {| let f = x: { y }: x + y; g = f 1; in g { y = 2; } |};
  [%expect {| 3 |}];
  test_parse_and_eval {| let f = { x, ... }: y: x + y; g = f { x = 1; z = 3; }; in g 2 |};
  [%expect {| 3 |}]
;;

let%expect_test "lexical scoping" =
  test_parse_and_eval
    {|
    let f =
      let x = 4; in
      y: x + y;
    in
    [ (f 1) (f 12) ] |};
  [%expect {| [ 5 16 ] |}]
;;

module%test Lang_tests = struct
  let%expect_test "lang tests" =
    let dir = Unix.opendir "lang" in
    let cwd = Unix.getcwd () in
    let env = Nox.Env.create ~directory:(File_path.Absolute.of_string (cwd ^/ "lang")) in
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
               path
               |> Nox.Parser.parse_file
               |> Nox.eval ~env par
               |> Nox.Value.deep_force par))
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
            | Ok value ->
              let exp_path = String.chop_suffix_exn path ~suffix:".nix" ^ ".exp" in
              if Stdlib.Sys.file_exists exp_path
              then (
                let expected = In_channel.read_all exp_path |> String.rstrip in
                let actual =
                  Nox.Value.to_string par value
                  |> String.substr_replace_all ~pattern:cwd ~with_:"/pwd"
                in
                if not (String.equal expected actual)
                then
                  print_cr
                    ~hide_positions:true
                    ~hide_paths:true
                    [%message
                      "Wrong result"
                        (path : Filename.t)
                        (expected : string)
                        (actual : string)])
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
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-abs-path-fatal.nix)
        (value (Path foo)))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-dup-dynamic-attrs.nix)
        (value (Attrs ((attrs ((set (Attrs ((attrs ((b (Integer 2)))))))))))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-dynamic-attrs-let-3.nix)
        (value (Integer 1)))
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
        (path eval-fail-short-path-literal.nix)
        (value (
          Path
          subdir)))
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
        (path eval-okay-any-all.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-arithmetic.nix)
        (err (
          "File \"eval-okay-arithmetic.nix\", line LINE, characters C1-C2:\n3 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrnames.nix)
        (err (
          "\nFile \"eval-okay-attrnames.nix\", line LINE, characters C1-C2:\n10 |   // rec {\n       ^\nError: [lexer] unexpected character: '/\n")))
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
        (err ("Identifier not bound" (ident toString))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs4.nix)
        (err (
          "\nFile \"eval-okay-attrs4.nix\", line LINE, characters C1-C2:\n12 |   (as ? x)\n           ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs5.nix)
        (err (
          "\nFile \"eval-okay-attrs5.nix\", line LINE, characters C1-C2:\n9 |   or = x: y: x || y;\n      ^^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs6.nix)
        (err (
          "\nFile \"eval-okay-attrs6.nix\", line LINE, characters C1-C2:\n3 |   __overrides = {\n      ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-autoargs.nix)
        (expected "\"xyzzy!xyzzy!foobar\"")
        (actual   <lambda>))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-backslash-newline-1.nix)
        (expected "\"a\\nb\"")
        (actual   "\"a\nb\""))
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
          "\nFile \"eval-okay-baseNameOf.nix\", line LINE, characters C1-C2:\n1 | assert baseNameOf \"\" == \"\";\n                              ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-break.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-add.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-dirOf.nix)
        (err ("Identifier not bound" (ident dirOf))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins.nix)
        (err (
          "\nFile \"eval-okay-builtins.nix\", line LINE, characters C1-C2:\n1 | assert builtins ? currentSystem;\n                    ^\nError: [parser] unexpected token\n")))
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
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-closure.nix)
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-comments.nix)
        (err (
          "\nFile \"eval-okay-comments.nix\", line LINE, characters C1-C2:\n12 | /* multiline comments */\n     ^\nError: [lexer] unexpected character: '/\n")))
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
          "\nFile \"eval-okay-concatmap.nix\", line LINE, characters C1-C2:\n4 |   (builtins.concatMap (x: if x / 2 * 2 == x then [ ] else [ x ]) (range 0 10))\n                                   ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-concatstringssep.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context-introspection.nix)
        (err (
          "\nFile \"eval-okay-context-introspection.nix\", line LINE, characters C1-C2:\n60 | ++ builtins.concatMap rules [\n      ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-convertHash.nix)
        (err (
          "\nFile \"eval-okay-convertHash.nix\", line LINE, characters C1-C2:\n24 |       ++ map2 f {\n            ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-curpos.nix)
        (err (
          "\nFile \"eval-okay-curpos.nix\", line LINE, characters C1-C2:\n3 |   x = __curPos;\n          ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deepseq.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with-inherit.nix)
        (err (
          "\nFile \"eval-okay-delayed-with-inherit.nix\", line LINE, characters C1-C2:\n29 |   pkgs = pkgs_ // (packageOverrides pkgs_);\n                    ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with.nix)
        (err (
          "\nFile \"eval-okay-delayed-with.nix\", line LINE, characters C1-C2:\n31 |       b = derivation (b.drvAttrs // { name = \"$\n                                      ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deprecate-cursed-or.nix)
        (err (
          "\nFile \"eval-okay-deprecate-cursed-or.nix\", line LINE, characters C1-C2:\n3 |   cursed0 = builtins.length (let or = 1; in [ (x: x) or ]);\n                                     ^^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-derivation-legacy.nix)
        (err (
          "\nFile \"eval-okay-derivation-legacy.nix\", line LINE, characters C1-C2:\n5 |   __structuredAttrs = true;\n      ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotdotslash-abs-fatal.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotslash-abs-fatal.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs-3.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs-3.nix\", line LINE, characters C1-C2:\n3 |   ${\"a\"} = 1;\n      ^\nError: [lexer] unexpected character: '$\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs-bare.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs-bare.nix\", line LINE, characters C1-C2:\n7 |   hasAttrs = { a.b = null; } ? ${aString}.b;\n                                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dynamic-attrs.nix)
        (err (
          "\nFile \"eval-okay-dynamic-attrs.nix\", line LINE, characters C1-C2:\n7 |   hasAttrs = { a.b = null; } ? \"${aString}\".b;\n                                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-elem.nix)
        (err ("Identifier not bound" (ident import))))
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
      ("Wrong result"
        (path eval-okay-equal-function-attrset-identical.nix)
        (expected true)
        (actual   false))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-equal-function-list-identical.nix)
        (expected true)
        (actual   false))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-filter.nix)
        (err (
          "\nFile \"eval-okay-filter.nix\", line LINE, characters C1-C2:\n3 | builtins.filter (x: x / 2 * 2 == x) (\n                          ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flake-ref-to-string.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flatten.nix)
        (err (
          "\nFile \"eval-okay-flatten.nix\", line LINE, characters C1-C2:\n3 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-float.nix)
        (err (
          "\nFile \"eval-okay-float.nix\", line LINE, characters C1-C2:\n4 |   ((0.5 + 0.5) * (2.0 + 0.5))\n                   ^\nError: [lexer] unexpected character: '*\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-floor-ceil.nix)
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-elements.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict-lazy-elements.nix\", line LINE, characters C1-C2:\n3 |   lst = builtins.foldl' (acc: x: acc ++ [ x ]) [ ] [ 42 (throw \"this shouldn't be evaluated\") ];\n                          ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-initial-accumulator.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict-lazy-initial-accumulator.nix\", line LINE, characters C1-C2:\n3 | builtins.foldl' (_: x: x) (throw \"This is never forced\") [\n                  ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict.nix)
        (err (
          "\nFile \"eval-okay-foldlStrict.nix\", line LINE, characters C1-C2:\n3 | builtins.foldl' (x: y: x + y) 0 (range 1 1000)\n                  ^\nError: [lexer] unexpected character: ''\n")))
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
          "\nFile \"eval-okay-fromjson-escapes.nix\", line LINE, characters C1-C2:\n4 |   ''\"quote \\\" reverse solidus \\\\ solidus \\/ backspace \\b formfeed \\f newline \\n carriage return \\r horizontal tab \\t 1 char unicode encoded backspace \\u0008 1 char unicode encoded e with accent \\u00e9 2 char unicode encoded s with caron \\u0161 3 char unicode encoded rightwards arrow \\u2192\"''\n      ^\nError: [lexer] unexpected character: ''\n")))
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
          "\nFile \"eval-okay-functionargs.nix\", line LINE, characters C1-C2:\n16 |     {\n         ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-functionargs.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-undefined.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getenv.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-groupBy.nix)
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashfile.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashstring.nix)
        (err ("Identifier not bound" (ident builtins))))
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
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-from.nix)
        (err (
          "\nFile \"eval-okay-inherit-from.nix\", line LINE, characters C1-C2:\n30 |     __overrides.y.d = [ ];\n         ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-intersectAttrs.nix)
        (err ("Identifier not bound" (ident builtins))))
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
          "\nFile \"eval-okay-list.nix\", line LINE, characters C1-C2:\n3 | let {\n        ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-listtoattrs.nix)
        (err (
          "\nFile \"eval-okay-listtoattrs.nix\", line LINE, characters C1-C2:\n11 |   b = builtins.listToAttrs (list ++ list);\n                                       ^\nError: [parser] unexpected token\n")))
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
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-mapattrs.nix)
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-merge-dynamic-attrs.nix)
        (expected
         "{ set1 = { a = 1; b = 2; }; set2 = { a = 1; b = 2; }; set3 = { a = 1; b = 2; }; set4 = { a = 1; b = 2; }; }")
        (actual
         "{ set1 = { b = 2; }; set2 = { a = 1; }; set3 = { a = 1; b = 2; }; set4 = { a = 1; b = 2; }; }"))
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
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-partition.nix)
        (err (
          "\nFile \"eval-okay-partition.nix\", line LINE, characters C1-C2:\n3 | builtins.partition (x: x / 2 * 2 == x) (\n                             ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path-string-interpolation.nix)
        (err (
          "\nFile \"eval-okay-path-string-interpolation.nix\", line LINE, characters C1-C2:\n9 |   home = ~/${foo};\n             ^\nError: [lexer] unexpected character: '~\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path.nix)
        (err (
          "\nFile \"eval-okay-path.nix\", line LINE, characters C1-C2:\n5 |     filter = path: _: baseNameOf path == \"data\";\n                       ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-pathexists.nix)
        (err (
          "\nFile \"eval-okay-pathexists.nix\", line LINE, characters C1-C2:\n4 | && !builtins.pathExists (builtins.toString lib.nix + \"/\")\n       ^\nError: [lexer] unexpected character: '!\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-patterns.nix)
        (err ("Identifier not bound" (ident x))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-print.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir-symlinked-directory.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readFileType.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readfile.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-redefine-builtin.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match.nix)
        (err (
          "\nFile \"eval-okay-regex-match.nix\", line LINE, characters C1-C2:\n11 | assert matches \"foobar\" \"foobar\";\n                                     ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match2.nix)
        (err (
          "\nFile \"eval-okay-regex-match2.nix\", line LINE, characters C1-C2:\n17 |       ''(.*)e?abi.*''\n           ^\nError: [lexer] unexpected character: ''\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-split.nix)
        (err (
          "\nFile \"eval-okay-regex-split.nix\", line LINE, characters C1-C2:\n9 |   ];\n       ^\nError: [parser] unexpected token\n")))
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
        (err ("Identifier not bound" (ident c))))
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
        (path eval-okay-replacestrings.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-scope-2.nix)
        (expected 1)
        (actual   3))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-scope-3.nix)
        (expected 4)
        (actual   3))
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
        (path eval-okay-search-path.nix)
        (err (
          "\nFile \"eval-okay-search-path.nix\", line LINE, characters C1-C2:\n4 | assert isFunction (import <fetchurl.nix>);\n                                                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-seq.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-sort.nix)
        (err (
          "\nFile \"eval-okay-sort.nix\", line LINE, characters C1-C2:\n12 |   (sort (x: y: y < x) [\n                      ^\nError: [lexer] unexpected character: '<\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-splitversion.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-string.nix)
        (err ("Identifier not bound" (ident toString))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-strings-as-attrs-names.nix)
        (err (
          "\nFile \"eval-okay-strings-as-attrs-names.nix\", line LINE, characters C1-C2:\n10 |   t3 = attr ? \"key 1\";\n                 ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring-context.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-symlink-resolution.nix)
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toJSON-peel.nix)
        (err (
          "\nFile \"eval-okay-toJSON-peel.nix\", line LINE, characters C1-C2:\n26 |     __toString = self: \"won\";\n         ^\nError: [lexer] unexpected character: '_\n")))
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
          "\nFile \"eval-okay-tojson.nix\", line LINE, characters C1-C2:\n23 |     __toString = self: self.a;\n         ^\nError: [lexer] unexpected character: '_\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml2.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval-failed-thunk-reeval.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval.nix)
        (err (
          "\nFile \"eval-okay-tryeval.nix\", line LINE, characters C1-C2:\n4 |     assert false;\n                    ^\nError: [parser] unexpected token\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-types.nix)
        (err (
          "\nFile \"eval-okay-types.nix\", line LINE, characters C1-C2:\n12 |   (isInt (1 / 2))\n                 ^\nError: [lexer] unexpected character: '/\n")))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-default.nix)
        (err (
          "\nFile \"eval-okay-url-literal-default.nix\", line LINE, characters C1-C2:\n2 | http:/example.com\n         ^\nError: [lexer] unexpected character: '/\n")))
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
        (err ("Identifier not bound" (ident import))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation.nix)
        (err ("Identifier not bound" (ident builtins))))
      (* CR require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation2.nix)
        (err ("Identifier not bound" (ident builtins))))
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
        (path eval-okay-zipAttrsWith.nix)
        (err (
          "\nFile \"eval-okay-zipAttrsWith.nix\", line LINE, characters C1-C2:\n7 |   map (n: { ${builtins.substring n 1 str} = n; }) (range 0 31)\n                ^\nError: [lexer] unexpected character: '$\n")))
      |}]
  ;;
end
