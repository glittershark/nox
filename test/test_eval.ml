open! Core
module Unix = Core_unix
open! Expect_test_helpers_core

let env =
  Nox.Env.create ~directory:(File_path.Absolute.of_string "/eval/directory")
  |> Nox.Env.with_builtins
;;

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
  let res = Nox.eval ~env par { desc = expr; loc = Nox.Location.none } in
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
  test_eval (Lit (Integer #1L));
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
  [%expect {| (Attrs ((attrs ((x (Thunk (Attrs ((attrs ((y (Integer 4)))))))))))) |}]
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

let%expect_test "!" =
  test_parse_and_eval "!true";
  [%expect {| false |}];
  test_parse_and_eval "!false";
  [%expect {| true |}]
;;

let%expect_test "*" =
  test_parse_and_eval "2 * 2";
  [%expect {| 4 |}];
  test_parse_and_eval "2 * 8";
  [%expect {| 16 |}]
;;

let%expect_test "/" =
  test_parse_and_eval "2 / 2";
  [%expect {| 1 |}];
  test_parse_and_eval "8 / 3";
  [%expect {| 2 |}]
;;

let%expect_test "<" =
  test_parse_and_eval "1 < 2";
  [%expect {| true |}];
  test_parse_and_eval "2 < 1";
  [%expect {| false |}];
  test_parse_and_eval "2 < 2";
  [%expect {| false |}];
  test_parse_and_eval "1 < 1.5";
  [%expect {| true |}];
  test_parse_and_eval "1.5 < 1";
  [%expect {| false |}];
  test_parse_and_eval {| "abc" < "abd" |};
  [%expect {| true |}];
  test_parse_and_eval {| "abc" < "ab" |};
  [%expect {| false |}];
  test_parse_and_eval {| "B" < "a" |};
  [%expect {| true |}];
  test_parse_and_eval "/a/b < /a/c";
  [%expect {| true |}];
  test_parse_and_eval "[1 2] < [1 3]";
  [%expect {| true |}];
  test_parse_and_eval "[1 2] < [1 2]";
  [%expect {| false |}];
  test_parse_and_eval "[1] < [1 2]";
  [%expect {| true |}];
  test_parse_and_eval "[1 2] < [1]";
  [%expect {| false |}];
  test_parse_and_eval "[] < [1]";
  [%expect {| true |}];
  test_parse_and_eval {| [[1 "a"]] < [[1 "b"]] |};
  [%expect {| true |}];
  (* Elements after the first difference aren't compared, or even evaluated *)
  test_parse_and_eval "[1 (assert false; 2)] < [2 3]";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval {| 1 < "a" |});
  [%expect {| (Failure "Cannot compare those things") |}];
  require_does_raise (fun () -> test_parse_and_eval "true < false");
  [%expect {| (Failure "Cannot compare those things") |}];
  require_does_raise (fun () -> test_parse_and_eval "{} < {}");
  [%expect {| (Failure "Cannot compare those things") |}]
;;

let%expect_test ">" =
  test_parse_and_eval "1 > 2";
  [%expect {| false |}];
  test_parse_and_eval "2 > 1";
  [%expect {| true |}];
  test_parse_and_eval "2 > 2";
  [%expect {| false |}];
  test_parse_and_eval "2.5 > 2";
  [%expect {| true |}];
  test_parse_and_eval {| "b" > "a" |};
  [%expect {| true |}];
  test_parse_and_eval "[1 3] > [1 2]";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval "null > null");
  [%expect {| (Failure "Cannot compare those things") |}]
;;

let%expect_test "<=" =
  test_parse_and_eval "1 <= 2";
  [%expect {| true |}];
  test_parse_and_eval "2 <= 1";
  [%expect {| false |}];
  test_parse_and_eval "2 <= 2";
  [%expect {| true |}];
  test_parse_and_eval "2 <= 2.0";
  [%expect {| true |}];
  test_parse_and_eval {| "a" <= "a" |};
  [%expect {| true |}];
  test_parse_and_eval "[1 2] <= [1 2]";
  [%expect {| true |}];
  test_parse_and_eval "[1 2 3] <= [1 2]";
  [%expect {| false |}];
  require_does_raise (fun () -> test_parse_and_eval {| 1 <= "a" |});
  [%expect {| (Failure "Cannot compare those things") |}]
;;

let%expect_test ">=" =
  test_parse_and_eval "1 >= 2";
  [%expect {| false |}];
  test_parse_and_eval "2 >= 1";
  [%expect {| true |}];
  test_parse_and_eval "2 >= 2";
  [%expect {| true |}];
  test_parse_and_eval "1.5 >= 2";
  [%expect {| false |}];
  test_parse_and_eval {| "a" >= "b" |};
  [%expect {| false |}];
  test_parse_and_eval "[1 2] >= [1 2]";
  [%expect {| true |}];
  test_parse_and_eval "/a/c >= /a/b";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval {| [1] >= ["a"] |});
  [%expect {| (Failure "Cannot compare those things") |}]
;;

let%expect_test "comparison precedence" =
  test_parse_and_eval "1 + 1 < 3 && 4 >= 2 * 2";
  [%expect {| true |}];
  test_parse_and_eval "let x = 3; y = 4; in x < y == true";
  [%expect {| true |}]
;;

let%expect_test "float arithmetic" =
  test_parse_and_eval "1.5 + 2.25";
  [%expect {| 3.75 |}];
  test_parse_and_eval "1 + 1.5";
  [%expect {| 2.5 |}];
  test_parse_and_eval "1.5 + 1";
  [%expect {| 2.5 |}];
  test_parse_and_eval "1.5 - 2";
  [%expect {| -0.5 |}];
  test_parse_and_eval "2 - 0.5";
  [%expect {| 1.5 |}];
  test_parse_and_eval "2.0 * 3";
  [%expect {| 6 |}];
  test_parse_and_eval "3 * 0.5";
  [%expect {| 1.5 |}];
  test_parse_and_eval "1 / 2.0";
  [%expect {| 0.5 |}];
  test_parse_and_eval "7.0 / 2";
  [%expect {| 3.5 |}];
  (* Integer division still truncates *)
  test_parse_and_eval "7 / 2";
  [%expect {| 3 |}];
  test_parse_and_eval "1.e308 * 10";
  [%expect {| inf |}];
  test_parse_and_eval "0 - 1.e308 * 10";
  [%expect {| -inf |}];
  test_parse_and_eval "1.e308 * 10 - 1.e308 * 10";
  [%expect {| -nan |}];
  require_does_raise (fun () -> test_parse_and_eval "1 / 0");
  [%expect {| "division by zero" |}];
  require_does_raise (fun () -> test_parse_and_eval "1.5 / 0");
  [%expect {| "division by zero" |}];
  require_does_raise (fun () -> test_parse_and_eval "1 / 0.0");
  [%expect {| "division by zero" |}];
  require_does_raise (fun () -> test_parse_and_eval "1 / (-0.0)");
  [%expect {| "division by zero" |}];
  require_does_raise (fun () -> test_parse_and_eval {|1.5 + "a"|});
  [%expect
    {|
    ("Cannot do arithmetic on"
      (op +)
      (v1 (Float  1.5))
      (v2 (String a)))
    |}];
  require_does_raise (fun () -> test_parse_and_eval "1.5 * true");
  [%expect
    {|
    ("Cannot do arithmetic on"
      (op *)
      (v1 (Float 1.5))
      (v2 (Bool  true)))
    |}]
;;

let%expect_test "integers are 64-bit" =
  test_parse_and_eval "9223372036854775807";
  [%expect {| 9223372036854775807 |}];
  (* Past OCaml's 63-bit [int] *)
  test_parse_and_eval "4611686018427387903 + 1";
  [%expect {| 4611686018427387904 |}];
  test_parse_and_eval "(0 - 9223372036854775807) - 1";
  [%expect {| -9223372036854775808 |}];
  test_parse_and_eval "3037000499 * 3037000499";
  [%expect {| 9223372030926249001 |}];
  test_parse_and_eval "(0 - 9223372036854775807 - 1) / 1";
  [%expect {| -9223372036854775808 |}];
  test_parse_and_eval "toString 9223372036854775807";
  [%expect {| "9223372036854775807" |}];
  test_parse_and_eval "9223372036854775807 > 4611686018427387904";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval "9223372036854775808");
  [%expect
    {| ("Line 1, characters 0-19:\n1 | 9223372036854775808\n    ^^^^^^^^^^^^^^^^^^^\nError: Integer literal overflow\n") |}]
;;

let%expect_test "integer overflow" =
  require_does_raise (fun () -> test_parse_and_eval "9223372036854775807 + 1");
  [%expect {| "integer overflow in adding 9223372036854775807 + 1" |}];
  require_does_raise (fun () -> test_parse_and_eval "(0 - 9223372036854775807) - 2");
  [%expect {| "integer overflow in subtracting -9223372036854775807 - 2" |}];
  require_does_raise (fun () -> test_parse_and_eval "9223372036854775807 * 2");
  [%expect {| "integer overflow in multiplying 9223372036854775807 * 2" |}];
  require_does_raise (fun () -> test_parse_and_eval "3037000500 * 3037000500");
  [%expect {| "integer overflow in multiplying 3037000500 * 3037000500" |}];
  require_does_raise (fun () ->
    test_parse_and_eval "(0 - 9223372036854775807 - 1) * (0 - 1)");
  [%expect {| "integer overflow in multiplying -9223372036854775808 * -1" |}];
  require_does_raise (fun () ->
    test_parse_and_eval "(0 - 9223372036854775807 - 1) / (0 - 1)");
  [%expect {| "integer overflow in dividing -9223372036854775808 / -1" |}];
  require_does_raise (fun () -> test_parse_and_eval "(-(0 - 9223372036854775807 - 1))");
  [%expect {| "integer overflow in subtracting 0 - -9223372036854775808" |}];
  (* Overflowing into a float is fine *)
  test_parse_and_eval "9223372036854775807 + 1.0";
  [%expect {| 9.22337e+18 |}]
;;

let%expect_test "integers and floats compare equal by value" =
  test_parse_and_eval "2.0 == 2";
  [%expect {| true |}];
  test_parse_and_eval "2 == 2.0";
  [%expect {| true |}];
  test_parse_and_eval "2.5 == 2";
  [%expect {| false |}];
  test_parse_and_eval "2 != 2.0";
  [%expect {| false |}];
  test_parse_and_eval "0 == -0.0";
  [%expect {| true |}];
  test_parse_and_eval "[ 1 2.0 ] == [ 1.0 2 ]";
  [%expect {| true |}];
  test_parse_and_eval "{ a = 1; } == { a = 1.0; }";
  [%expect {| true |}];
  (* The integer is converted to a float, losing precision, as in nix *)
  test_parse_and_eval "9007199254740993 == 9007199254740992.0";
  [%expect {| true |}]
;;

let%expect_test "float printing" =
  (* Like C++'s default stream formatting: [%g], with 6 significant digits *)
  test_parse_and_eval "150.0";
  [%expect {| 150 |}];
  test_parse_and_eval "0.1";
  [%expect {| 0.1 |}];
  test_parse_and_eval "1.0 / 3";
  [%expect {| 0.333333 |}];
  test_parse_and_eval "123456.0";
  [%expect {| 123456 |}];
  test_parse_and_eval "1234567.0";
  [%expect {| 1.23457e+06 |}];
  test_parse_and_eval "999999.5";
  [%expect {| 1e+06 |}];
  test_parse_and_eval "1.e20";
  [%expect {| 1e+20 |}];
  test_parse_and_eval "0.0001";
  [%expect {| 0.0001 |}];
  test_parse_and_eval "0.00001";
  [%expect {| 1e-05 |}];
  test_parse_and_eval "0.000123456789";
  [%expect {| 0.000123457 |}];
  test_parse_and_eval "[ 0.0 (-0.0) (-1.5) ]";
  [%expect {| [ 0 0 -1.5 ] |}];
  test_parse_and_eval "{ a = 2.5; b = [ 1.0 ]; }";
  [%expect {| { a = 2.5; b = [ 1 ]; } |}]
;;

let%expect_test "float literals" =
  test_parse_and_eval ".5";
  [%expect {| 0.5 |}];
  test_parse_and_eval "1.e20 == 100000000000000000000.0";
  [%expect {| true |}];
  test_parse_and_eval ".5e2 == 50.0";
  [%expect {| true |}];
  test_parse_and_eval "1.5E-3 == 0.0015";
  [%expect {| true |}];
  test_parse_and_eval "let e2 = 3; in [ (1.5e2 == 150.0) e2 ]";
  [%expect {| [ true 3 ] |}];
  test_parse_and_eval "1-1";
  [%expect {| 0 |}];
  require_does_raise (fun () -> test_parse_and_eval "01.5");
  [%expect {| "Expected function" |}]
;;

let%expect_test "unary negation of floats" =
  test_parse_and_eval "(-1.5)";
  [%expect {| -1.5 |}];
  test_parse_and_eval "let x = 1.5; in [ (-x) (--x) ]";
  [%expect {| [ -1.5 1.5 ] |}];
  test_parse_and_eval "(-1.5 < -1)";
  [%expect {| true |}];
  (* [-x] is [0 - x], so this is positive zero *)
  test_parse_and_eval "toString (-(0.0))";
  [%expect {| "0.000000" |}];
  require_does_raise (fun () -> test_parse_and_eval {|(-"a")|});
  [%expect {| ("Expected a number, but got:" (String a)) |}]
;;

let%expect_test "unary negation" =
  test_parse_and_eval "(-4)";
  [%expect {| -4 |}];
  test_parse_and_eval "let x = 4; in -x";
  [%expect {| -4 |}];
  test_parse_and_eval "let x = 4; in --x";
  [%expect {| 4 |}];
  test_parse_and_eval "let x = -4; in -x";
  [%expect {| 4 |}]
;;

let%expect_test "implication" =
  test_parse_and_eval "true -> false";
  [%expect {| false |}];
  test_parse_and_eval {|false -> throw "no" |};
  [%expect {| true |}];
  test_parse_and_eval {| true -> true |};
  [%expect {| true |}];
  test_parse_and_eval {| false -> true |};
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

let%expect_test "assert" =
  test_parse_and_eval "assert true; 4";
  [%expect {| 4 |}];
  require_does_raise (fun () -> test_parse_and_eval "assert (4 == 7); 4");
  [%expect {| "Assertion failed" |}]
;;

let%expect_test "dynamic attrs" =
  test_parse_and_eval {| let bar = "b"; foo = { b = 1; }; in foo.${bar} |};
  [%expect {| 1 |}];
  test_parse_and_eval {| { a.b = 2; }.${"a"}.${"b"} |};
  [%expect {| 2 |}];
  test_parse_and_eval {| { ab = 3; }.${"a" + "b"} |};
  [%expect {| 3 |}];
  test_parse_and_eval {| let x = "y"; in { y.z = 4; }.${x}.z |};
  [%expect {| 4 |}];
  test_parse_and_eval {| { a = 1; }.${"b"} or 5 |};
  [%expect {| 5 |}];
  test_parse_and_eval {| [ ({ a = 1; } ? ${"a"}) ({ a = 1; } ? ${"b"}) ] |};
  [%expect {| [ true false ] |}];
  test_parse_and_eval {| let k = "x"; in { ${k}.y = 1; a.${k} = 2; } |};
  [%expect {| { a = { x = 2; }; x = { y = 1; }; } |}];
  test_parse_and_eval {| let k = "x"; in rec { ${k} = 1; y = 2; } |};
  [%expect {| { x = 1; y = 2; } |}];
  test_parse_and_eval {| { ${"a b"} = 1; } |};
  [%expect {| { "a b" = 1; } |}];
  test_parse_and_eval {| (x: x.${"a"}) { a = 6; } |};
  [%expect {| 6 |}];
  require_does_raise (fun () -> test_parse_and_eval {| { a = 1; }.${"b"} |});
  [%expect {| ("Attr not found" (path ((String_attr ((Lit b)))))) |}];
  require_does_raise (fun () -> test_parse_and_eval {| { ${1} = 1; } |});
  [%expect {| "Cannot coerce an integer to a string" |}]
;;

let%expect_test "dynamic attrs named null are skipped" =
  test_parse_and_eval {| { ${null} = true; } |};
  [%expect {| { } |}];
  test_parse_and_eval {| { ${null} = 1; ${null} = 2; } |};
  [%expect {| { } |}];
  test_parse_and_eval {| { a.${null} = 1; } |};
  [%expect {| { a = { }; } |}];
  test_parse_and_eval {| { ${null}.a = 1; } |};
  [%expect {| { } |}];
  test_parse_and_eval {| { ${null} = throw "x"; a.${null} = 2; a.b = 3; } |};
  [%expect {| { a = { b = 3; }; } |}];
  test_parse_and_eval {| rec { ${null} = 1; b = 2; } |};
  [%expect {| { b = 2; } |}];
  test_parse_and_eval
    {| let k = null; in { ${k} = 1; ${if true then "x" else null} = 2; } |};
  [%expect {| { x = 2; } |}];
  (* Selecting with a null name is still an error *)
  require_does_raise (fun () -> test_parse_and_eval {| { a = 1; }.${null} |});
  [%expect {| "Cannot coerce null to a string" |}];
  require_does_raise (fun () -> test_parse_and_eval {| { a = 1; } ? ${null} |});
  [%expect {| "Cannot coerce null to a string" |}];
  (* Nix raises here, as ["${null}"] can't coerce null to a string, but we can't tell
     ["${e}"] from [${e}] apart *)
  test_parse_and_eval ~compare_against_nix:false {| { "${null}" = 1; } |};
  [%expect {| { } |}]
;;

let%expect_test "dynamic attrs in recursive scope" =
  test_parse_and_eval {| rec { x = "y"; ${x} = 1; } |};
  test_parse_and_eval {| rec { x = "y"; "${x}" = 1; } |};
  test_parse_and_eval {| rec { x = "y"; a."${x}" = 1; } |};
  test_parse_and_eval {| let x = "y"; a.${x} = 1; in a |};
  test_parse_and_eval {| let a.${x} = 1; x = "y"; in a |};
  test_parse_and_eval {| rec { a.${x} = 1; x = "y"; } |};
  test_parse_and_eval {| rec { b = "c"; x = b; ${x} = 1; } |};
  test_parse_and_eval {| rec { a.b = "y"; ${a.b} = 1; } |};
  test_parse_and_eval {| rec { x = "y"; ${x}.${x} = x; } |};
  test_parse_and_eval {| rec { x = "y"; a."${x}" = 1; a.z = x; } |};
  test_parse_and_eval {| with { x = "w"; }; rec { x = "y"; ${x} = 1; } |};
  test_parse_and_eval {| let x = "o"; in { x = "y"; ${x} = 1; } |};
  (* Null names are skipped in the recursive scope too *)
  test_parse_and_eval {| rec { x = null; ${x} = 1; a.${x} = 2; b = 3; } |};
  (* Nested attrsets are lazy, so their names aren't evaluated unless needed *)
  test_parse_and_eval {| rec { a.${throw "x"} = 1; b = 2; }.b |};
  [%expect
    {|
    { x = "y"; y = 1; }
    { x = "y"; y = 1; }
    { a = { y = 1; }; x = "y"; }
    { y = 1; }
    { y = 1; }
    { a = { y = 1; }; x = "y"; }
    { b = "c"; c = 1; x = "c"; }
    { a = { b = "y"; }; y = 1; }
    { x = "y"; y = { y = "y"; }; }
    { a = { y = 1; z = "y"; }; x = "y"; }
    { x = "y"; y = 1; }
    { o = 1; x = "y"; }
    { a = { }; b = 3; x = null; }
    2
    |}];
  (* Dynamic attributes aren't in scope by name *)
  require_does_raise (fun () ->
    test_parse_and_eval {| rec { x = "y"; ${x} = 1; z = y; } |});
  [%expect {| ("Identifier not bound" (ident y)) |}]
;;

let%expect_test "dynamic attrs already defined" =
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = 1; ${k} = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k} = 2; a = 1; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k} = 1; ${k} = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a.b = 1; ${k}.c = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k}.b = 1; ${k}.c = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = { b = 1; }; ${k}.c = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in rec { a = 1; ${k} = 2; } |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "k"; in { inherit k; ${k} = 1; } |});
  [%expect {| ("Dynamic attribute already defined" k) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in let a = 1; b.${k} = 2; b.a = 3; in b |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "b"; in { a.${k} = 1; a.b = 2; } |});
  [%expect {| ("Dynamic attribute already defined" b) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "b"; in { a.${k}.c = 1; a.${k}.d = 2; } |});
  [%expect {| ("Dynamic attribute already defined" b) |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = 1; ${k} = 2; }.a |});
  [%expect {| ("Dynamic attribute already defined" a) |}];
  (* No collision, or (in the first) one in a nested attrset that isn't evaluated *)
  test_parse_and_eval {| let k = "b"; in { a.b = 1; a.${k} = 2; c = 3; }.c |};
  test_parse_and_eval {| let k = "a"; in { inherit k; ${k} = 1; } |};
  test_parse_and_eval {| let k = "a"; in { a.b = 1; a = { c = 2; }; } |};
  test_parse_and_eval
    {| let k = "c"; in { a = 1; ${null} = 2; b.${k} = 4; b.${null} = 5; } |};
  test_parse_and_eval {| rec { x = "y"; a.${x}.b = 1; a.${x + "z"}.c = 2; a.q = x; } |};
  [%expect
    {|
    3
    { a = 1; k = "a"; }
    { a = { b = 1; c = 2; }; }
    { a = 1; b = { c = 4; }; }
    { a = { q = "y"; y = { b = 1; }; yz = { c = 2; }; }; x = "y"; }
    |}]
;;

let%expect_test "inherit scope" =
  (* [inherit x] looks [x] up outside a recursive attrset, while [inherit (e) x] evaluates
     [e] inside it *)
  test_parse_and_eval {| let x = 1; in rec { inherit x; y = x; } |};
  test_parse_and_eval {| let x = 1; in with { x = 2; }; let inherit x; in x |};
  test_parse_and_eval {| let a = { x = 1; }; in rec { a = { x = 2; }; inherit (a) x; } |};
  test_parse_and_eval {| rec { inherit (a) x; a = { x = 3; }; } |};
  require_does_raise (fun () ->
    test_parse_and_eval {| let x = 1; in { inherit x; x = 2; } |});
  [%expect
    {|
    { x = 1; y = 1; }
    1
    { a = { x = 2; }; x = 2; }
    { a = { x = 3; }; x = 3; }
    ("Attribute already defined" x)
    |}]
;;

let%expect_test "static dynamic attrs in inherit and let" =
  test_parse_and_eval {| let ${"a"} = 1; in a |};
  [%expect {| 1 |}];
  test_parse_and_eval {| let a = 1; in { inherit ${"a"}; } |};
  [%expect {| { a = 1; } |}];
  test_parse_and_eval {| { inherit ({ b = 2; }) ${"b"}; } |};
  [%expect {| { b = 2; } |}];
  test_parse_and_eval {| rec { ${"c"} = d; d = 1; b = c; } |};
  [%expect {| { b = 1; c = 1; d = 1; } |}];
  test_parse_and_eval
    {| let ${("a")} = 1; ${''b''} = 2; in { inherit ${(''a'')} ${"b"}; } |};
  [%expect {| { a = 1; b = 2; } |}];
  test_parse_and_eval {| let ${"a"}.${"b"} = 1; in a |};
  [%expect {| { b = 1; } |}]
;;

let%expect_test "has_attr" =
  test_parse_and_eval "{} ? x";
  [%expect {| false |}];
  test_parse_and_eval "{ x = 1; } ? x";
  [%expect {| true |}];
  test_parse_and_eval {| let att = "x"; in { x = 1; } ? "${att}" |};
  [%expect {| true |}];
  test_parse_and_eval {| let att = "y"; in { x = 1; } ? "${att}" |};
  [%expect {| false |}];
  test_parse_and_eval {| { x.y.z = 1; } ? x.y.z |};
  [%expect {| true |}];
  test_parse_and_eval {| { x.y.z = 1; } ? x.y.z.w |};
  [%expect {| false |}];
  test_parse_and_eval {| { x.y = [ 1 ]; } ? x.y.z |};
  [%expect {| false |}]
;;

let%expect_test "builtins" =
  test_parse_and_eval "builtins.isNull null";
  [%expect {| true |}];
  test_parse_and_eval "builtins.isNull 4";
  [%expect {| false |}];
  test_parse_and_eval "let f = builtins.isNull; in [ (f null) (f 1) ]";
  [%expect {| [ true false ] |}];
  test_parse_and_eval "builtins.isNull (let x = null; in x)";
  [%expect {| true |}];
  test_parse_and_eval ~compare_against_nix:false "builtins.isNull";
  [%expect {| «primop isNull» |}]
;;

let%expect_test "builtin arities" =
  test_parse_and_eval "builtins.head [ 1 2 ]";
  [%expect {| 1 |}];
  test_parse_and_eval "builtins.sub 10 3";
  [%expect {| 7 |}];
  test_parse_and_eval {|builtins.substring 1 3 "abcdef"|};
  [%expect {| "bcd" |}];
  (* Partial application *)
  test_parse_and_eval ~compare_against_nix:false "builtins.sub 10";
  [%expect {| <lambda> |}];
  test_parse_and_eval "(builtins.sub 10) 3";
  [%expect {| 7 |}];
  test_parse_and_eval "let f = builtins.sub 10; in [ (f 3) (f 4) ]";
  [%expect {| [ 7 6 ] |}];
  test_parse_and_eval {|(builtins.substring 1) 3 "abcdef"|};
  [%expect {| "bcd" |}];
  test_parse_and_eval {|(builtins.substring 1 3) "abcdef"|};
  [%expect {| "bcd" |}];
  test_parse_and_eval {|((builtins.substring 1) 3) "abcdef"|};
  [%expect {| "bcd" |}];
  (* Over-application, of a builtin which returns a function *)
  test_parse_and_eval "builtins.head [ builtins.sub ] 10 3";
  [%expect {| 7 |}];
  test_parse_and_eval "builtins.head [ (x: y: x - y) ] 10 3";
  [%expect {| 7 |}];
  test_parse_and_eval "builtins.head [ (builtins.sub 10) ] 3";
  [%expect {| 7 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.sub 10 3 2");
  [%expect {| "Expected function" |}]
;;

let%expect_test "arguments are lazy" =
  test_parse_and_eval "(x: y: x) 1 (assert false; 2)";
  [%expect {| 1 |}];
  test_parse_and_eval "let f = x: 1; in f (f (assert false; 2))";
  [%expect {| 1 |}];
  test_parse_and_eval "(x: 1) (with (assert false; { }); y)";
  [%expect {| 1 |}];
  test_parse_and_eval "(x: 1) (let y = assert false; 2; in y)";
  [%expect {| 1 |}];
  (* Arguments are still evaluated when they're used *)
  test_parse_and_eval "(x: y: x + y) 1 (let z = 2; in z)";
  [%expect {| 3 |}];
  require_does_raise (fun () -> test_parse_and_eval "(x: y: y) 1 (assert false; 2)");
  [%expect {| "Assertion failed" |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.sub 1 (assert false; 2)");
  [%expect {| "Assertion failed" |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.substring 0 (assert false; 1) "abc"|});
  [%expect {| "Assertion failed" |}]
;;

let%expect_test "default arguments can refer to other arguments" =
  let test expr = require_does_not_raise (fun () -> test_parse_and_eval expr) in
  test "({ a, b ? a }: b) { a = 1; }";
  [%expect {| 1 |}];
  (* The order of the formals doesn't matter *)
  test "({ b ? a, a }: b) { a = 1; }";
  [%expect {| 1 |}];
  test "({ a ? 1, b ? a + 1 }: b) { }";
  [%expect {| 2 |}];
  (* Arguments shadow bindings from where the function was defined *)
  test "let a = 5; in ({ a, b ? a }: b) { a = 1; }";
  [%expect {| 1 |}];
  (* Including the @-pattern, on either side *)
  test "({ a ? args.b, ... }@args: a) { b = 3; }";
  [%expect {| 3 |}];
  test "(args@{ a ? args.b, ... }: a) { b = 3; }";
  [%expect {| 3 |}]
;;

let%expect_test "let and rec bindings take precedence over with" =
  let test expr = require_does_not_raise (fun () -> test_parse_and_eval expr) in
  test "let x = 1; y = with { x = 2; }; x; in y";
  [%expect {| 1 |}];
  test "let x = 1; f = with { x = 2; }; _: x; in f 0";
  [%expect {| 1 |}];
  test "(rec { x = 1; y = with { x = 2; }; x; }).y";
  [%expect {| 1 |}]
;;

let%expect_test "list elements are lazy" =
  test_parse_and_eval "builtins.head [ 1 (assert false; 2) ]";
  [%expect {| 1 |}];
  test_parse_and_eval "[ (assert false; 1) ] == [ ]";
  [%expect {| false |}];
  (* Elements are still evaluated when the list is forced *)
  test_parse_and_eval "[ (1 + 1) [ (2 + 2) ] ]";
  [%expect {| [ 2 [ 4 ] ] |}];
  require_does_raise (fun () -> test_parse_and_eval "[ (assert false; 1) ]");
  [%expect {| "Assertion failed" |}]
;;

let%expect_test "inherit doesn't force with" =
  test_parse_and_eval "(with (assert false; { }); { inherit x; y = 1; }).y";
  [%expect {| 1 |}];
  test_parse_and_eval "with { x = 1; }; { inherit x; }";
  [%expect {| { x = 1; } |}];
  test_parse_and_eval "let x = 2; in with { x = 1; }; { inherit x; }";
  [%expect {| { x = 2; } |}]
;;

let%expect_test "scope of bindings in recursive attrsets" =
  test_parse_and_eval "let x = 1; in (rec { a = x; }).a";
  [%expect {| 1 |}];
  test_parse_and_eval "let x = 1; in (rec { a = x; x = 2; }).a";
  [%expect {| 2 |}];
  test_parse_and_eval "(rec { a = b; b = 1; }).a";
  [%expect {| 1 |}];
  test_parse_and_eval "(rec { f = _: b; b = 1; }).f 0";
  [%expect {| 1 |}];
  test_parse_and_eval "(rec { inherit (s) a; s = { a = 1; }; }).a";
  [%expect {| 1 |}];
  test_parse_and_eval "let s = { a = 2; }; in (rec { inherit (s) a; s = { a = 1; }; }).a";
  [%expect {| 1 |}];
  test_parse_and_eval "let s = { a = 2; }; in { inherit (s) a; s = { a = 1; }; }.a";
  [%expect {| 2 |}]
;;

let%expect_test "values that are cheap to evaluate aren't thunked" =
  let test = test_parse_and_eval ~force:false ~print:false ~compare_against_nix:false in
  test "let x = 1; in [ 1 x (x + 1) ]";
  [%expect
    {|
    (List (
      (Integer 1)
      (Integer 1)
      (Thunk (Integer 2))))
    |}];
  test "let x = 1; in { a = 1; b = x; c = x + 1; inherit x; }";
  [%expect
    {|
    (Attrs ((
      attrs (
        (a (Integer 1))
        (b (Integer 1))
        (c (Thunk (Integer 2)))
        (x (Integer 1))))))
    |}];
  (* In a recursive attrset, only literals and names from outside it *)
  test "let x = 1; in rec { a = 1; b = x; c = a; }";
  [%expect
    {|
    (Attrs ((
      attrs (
        (a (Integer 1))
        (b (Integer 1))
        (c (Thunk (Integer 1)))))))
    |}]
;;

let%expect_test "true, false, and null are identifiers, not tokens" =
  test_parse_and_eval "let true = 4; in true";
  [%expect {| 4 |}];
  test_parse_and_eval "let null = 8; in null";
  [%expect {| 8 |}];
  test_parse_and_eval "let false = 12; in false";
  [%expect {| 12 |}]
;;

module%test Lang_tests = struct
  let%expect_test "lang tests" =
    let dir = Unix.opendir "lang" in
    let cwd = Unix.getcwd () in
    let env =
      Nox.Env.create ~directory:(File_path.Absolute.of_string (cwd ^/ "lang"))
      |> Nox.Env.with_builtins
    in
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
               File_path.Absolute.of_string (cwd ^/ path)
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
                    ~cr:CR_soon
                    ~hide_positions:true
                    ~hide_paths:true
                    [%message
                      "Wrong result"
                        (path : Filename.t)
                        (expected : string)
                        (actual : string)])
            | Error err ->
              print_cr
                ~cr:CR_soon
                ~hide_positions:true
                ~hide_paths:true
                [%message "Unexpected error" (path : Filename.t) (err : Error.t)]);
           true
         | `Fail ->
           (match force result with
            | Error _ -> ()
            | Ok value ->
              print_cr
                ~cr:CR_soon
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
      ("Unexpected ok"
        (path eval-fail-abs-path-fatal.nix)
        (value (Path foo)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-blackhole.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-dup-dynamic-attrs.nix)
        (value (Attrs ((attrs ((set (Attrs ((attrs ((b (Integer 2)))))))))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-infinite-recursion-builtin.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-infinite-recursion-lambda.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-recursion.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-fail-scope-5.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-set-override.nix)
        (value (Attrs ((attrs ((__overrides (Integer 1))))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected ok"
        (path eval-fail-short-path-literal.nix)
        (value (
          Path
          subdir)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-any-all.nix)
        (err ("Identifier not bound" (ident any))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-arithmetic.nix)
        (err ("Identifier not bound" (ident foldl'))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrnames.nix)
        (err ("Attr not found" (path ((Ident_attr attrValues))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error" (path eval-okay-attrs.nix) (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs2.nix)
        (err ("Attr not found" (path ((Ident_attr hasAttr))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs5.nix)
        (err ("Expected an attribute set, but got:" (Integer 123))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-attrs6.nix)
        (expected
         "{ __overrides = { bar = \"qux\"; }; bar = \"qux\"; foo = \"bar\"; }")
        (actual "{ __overrides = { bar = \"qux\"; }; foo = \"bar\"; }"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-autoargs.nix)
        (expected "\"xyzzy!xyzzy!foobar\"")
        (actual   <lambda>))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-baseNameOf.nix)
        (err ("Identifier not bound" (ident baseNameOf))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-break.nix)
        (err ("Attr not found" (path ((Ident_attr break))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-add.nix)
        (err ("Attr not found" (path ((Ident_attr add))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-dirOf.nix)
        (err ("Identifier not bound" (ident dirOf))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins.nix)
        (err  "Assertion failed"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-callable-attrs.nix)
        (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-catattrs.nix)
        (err ("Attr not found" (path ((Ident_attr catAttrs))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-closure.nix)
        (err ("Identifier not bound" (ident lessThan))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error" (path eval-okay-concat.nix) (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-concatmap.nix)
        (err ("Attr not found" (path ((Ident_attr concatMap))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context-introspection.nix)
        (err ("Attr not found" (path ((Ident_attr concatMap))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context.nix)
        (err ("Identifier not bound" (ident baseNameOf))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-convertHash.nix)
        (err ("Attr not found" (path ((Ident_attr tail))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-curpos.nix)
        (err ("Identifier not bound" (ident __curPos))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deepseq.nix)
        (err ("Attr not found" (path ((Ident_attr deepSeq))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with-inherit.nix)
        (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-delayed-with.nix)
        (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deprecate-cursed-or.nix)
        (err (
          "File \"eval-okay-deprecate-cursed-or.nix\", line LINE, characters C1-C2:\n3 |   cursed0 = builtins.length (let or = 1; in [ (x: x) or ]);\n                                     ^^\nError: [parser] unexpected token\n")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-derivation-legacy.nix)
        (err ("Attr not found" (path ((Ident_attr derivationStrict))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotdotslash-abs-fatal.nix)
        (err ("Attr not found" (path ((Ident_attr isPath))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-dotslash-abs-fatal.nix)
        (err ("Attr not found" (path ((Ident_attr isPath))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-elem.nix)
        (err ("Attr not found" (path ((Ident_attr elem))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-eq-derivations.nix)
        (err ("Identifier not bound" (ident derivation))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-filter.nix)
        (err ("Attr not found" (path ((Ident_attr filter))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flake-ref-to-string.nix)
        (err ("Attr not found" (path ((Ident_attr flakeRefToString))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flatten.nix)
        (err ("Identifier not bound" (ident isList))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-float.nix)
        (err ("Attr not found" (path ((Ident_attr add))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-floor-ceil.nix)
        (err ("Attr not found" (path ((Ident_attr floor))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-elements.nix)
        (err ("Attr not found" (path ((Ident_attr foldl'))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict-lazy-initial-accumulator.nix)
        (err ("Attr not found" (path ((Ident_attr foldl'))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-foldlStrict.nix)
        (err ("Attr not found" (path ((Ident_attr foldl'))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML-timestamps.nix)
        (err ("Attr not found" (path ((Ident_attr fromTOML))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML.nix)
        (err ("Attr not found" (path ((Ident_attr fromTOML))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson-escapes.nix)
        (err ("Attr not found" (path ((Ident_attr fromJSON))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson.nix)
        (err ("Attr not found" (path ((Ident_attr fromJSON))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-functionargs.nix)
        (err (Failure TODO)))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-functionargs.nix)
        (err ("Attr not found" (path ((Ident_attr unsafeGetAttrPos))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-undefined.nix)
        (err ("Attr not found" (path ((Ident_attr unsafeGetAttrPos))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos.nix)
        (err ("Attr not found" (path ((Ident_attr unsafeGetAttrPos))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getenv.nix)
        (err ("Attr not found" (path ((Ident_attr getEnv))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-groupBy.nix)
        (err ("Attr not found" (path ((Ident_attr groupBy))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashfile.nix)
        (err ("Attr not found" (path ((Ident_attr hashFile))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashstring.nix)
        (err ("Attr not found" (path ((Ident_attr hashString))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-home-path-warn.nix)
        (err (
          "File \"eval-okay-home-path-warn.nix\", line LINE, characters C1-C2:\n1 | builtins.isPath ~foo\n                    ^\nError: [lexer] unexpected character: '~\n")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-import.nix)
        (err ("Identifier not bound" (ident scopedImport))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-ind-string.nix)
        (expected
         "\"This is an indented multi-line string\\nliteral.  An amount of whitespace at\\nthe start of each line matching the minimum\\nindentation of all lines in the string\\nliteral together will be removed.  Thus,\\nin this case four spaces will be\\nstripped from each line, even though\\n  THIS LINE is indented six spaces.\\n\\nAlso, empty lines don't count in the\\ndetermination of the indentation level (the\\nprevious empty line has indentation 0, but\\nit doesn't matter).\\nIf the string starts with whitespace\\n  followed by a newline, it's stripped, but\\n  that's not the case here. Two spaces are\\n  stripped because of the \\\"  \\\" at the start. \\nThis line is indented\\na bit further.\\nAnti-quotations, like so, are\\nalso allowed.\\n  The \\\\ is not special here.\\n' can be followed by any character except another ', e.g. 'x'.\\nLikewise for $, e.g. $$ or $varName.\\nBut ' followed by ' is special, as is $ followed by {.\\nIf you want them, use anti-quotations: '', \\${.\\n   Tabs are not interpreted as whitespace (since we can't guess\\n   what tab settings are intended), so don't use them.\\n\\tThis line starts with a space and a tab, so only one\\n   space will be stripped from each line.\\nAlso note that if the last line (just before the closing ' ')\\nconsists only of whitespace, it's ignored.  But here there is\\nsome non-whitespace stuff, so the line isn't removed. \\nThis shows a hacky way to preserve an empty line after the start.\\nBut there's no reason to do so: you could just repeat the empty\\nline.\\n  Similarly you can force an indentation level,\\n  in this case to 2 spaces.  This works because the anti-quote\\n  is significant (not whitespace).\\nstart on network-interfaces\\n\\nstart script\\n\\n  rm -f opengl-driver\\n  ln -sf 123 opengl-driver\\n\\n  rm -f slim.log\\n   \\nend script\\n\\nenv SLIM_CFGFILE=abc\\nenv SLIM_THEMESDIR=def\\nenv FONTCONFIG_FILE=fonts.conf  \\t\\t\\t\\t# !!! cleanup\\nenv XKB_BINDIR=bin         \\t\\t\\t\\t# Needed for the Xkb extension.\\nenv LD_LIBRARY_PATH=lib:lib:lib/          # related to xorg-sys-opengl - needed to load libglx for (AI)GLX support (for compiz)\\n\\nenv XORG_DRI_DRIVER_PATH=drivers/ \\n\\nexec slim\\nEscaping of ' followed by ': ''\\nEscaping of $ followed by {: \\${\\nAnd finally to interpret \\\\n etc. as in a string: \\n, \\r, \\t.\\nfoo\\n'bla'\\nbar\\ncut -d $'\\\\t' -f 1\\nending dollar $$\\n\"")
        (actual
         "\"This is an indented multi-line string\\nliteral.  An amount of whitespace at\\nthe start of each line matching the minimum\\nindentation of all lines in the string\\nliteral together will be removed.  Thus,\\nin this case four spaces will be\\nstripped from each line, even though\\n  THIS LINE is indented six spaces.\\n\\nAlso, empty lines don't count in the\\ndetermination of the indentation level (the\\nprevious empty line has indentation 0, but\\nit doesn't matter).\\nIf the string starts with whitespace\\n  followed by a newline, it's stripped, but\\n  that's not the case here. Two spaces are\\n  stripped because of the \\\"  \\\" at the start. \\nThis line is indented\\na bit further.\\nAnti-quotations, like so, are\\nalso allowed.\\n  The \\\\ is not special here.\\n' can be followed by any character except another ', e.g. 'x'.\\nLikewise for \\$, e.g. \\$\\$ or \\$varName.\\nBut ' followed by ' is special, as is \\$ followed by {.\\nIf you want them, use anti-quotations: '', \\${.\\n   Tabs are not interpreted as whitespace (since we can't guess\\n   what tab settings are intended), so don't use them.\\n\tThis line starts with a space and a tab, so only one\\n   space will be stripped from each line.\\nAlso note that if the last line (just before the closing ' ')\\nconsists only of whitespace, it's ignored.  But here there is\\nsome non-whitespace stuff, so the line isn't removed. \\nThis shows a hacky way to preserve an empty line after the start.\\nBut there's no reason to do so: you could just repeat the empty\\nline.\\n  Similarly you can force an indentation level,\\n  in this case to 2 spaces.  This works because the anti-quote\\n  is significant (not whitespace).\\nstart on network-interfaces\\n\\nstart script\\n\\n  rm -f opengl-driver\\n  ln -sf 123 opengl-driver\\n\\n  rm -f slim.log\\n   \\nend script\\n\\nenv SLIM_CFGFILE=abc\\nenv SLIM_THEMESDIR=def\\nenv FONTCONFIG_FILE=fonts.conf  \t\t\t\t# !!! cleanup\\nenv XKB_BINDIR=bin         \t\t\t\t# Needed for the Xkb extension.\\nenv LD_LIBRARY_PATH=lib:lib:lib/          # related to xorg-sys-opengl - needed to load libglx for (AI)GLX support (for compiz)\\n\\nenv XORG_DRI_DRIVER_PATH=drivers/ \\n\\nexec slim\\nEscaping of ' followed by ': ''\\nEscaping of \\$ followed by {: \\${\\nAnd finally to interpret \\\\n etc. as in a string: \\n, \r, \t.\\nfoo\\n'bla'\\nbar\\ncut -d \\$'\\\\t' -f 1\\nending dollar \\$\\$\\n\""))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-attr-pos.nix)
        (err ("Attr not found" (path ((Ident_attr unsafeGetAttrPos))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-from.nix)
        (err ("Attr not found" (path ((Ident_attr trace))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-intersectAttrs.nix)
        (err ("Attr not found" (path ((Ident_attr intersectAttrs))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-list.nix)
        (err ("Identifier not bound" (ident tail))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-listtoattrs.nix)
        (err ("Attr not found" (path ((Ident_attr listToAttrs))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-map.nix)
        (err ("Identifier not bound" (ident tail))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-mapattrs.nix)
        (err ("Attr not found" (path ((Ident_attr mapAttrs))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-merge-dynamic-attrs.nix)
        (expected
         "{ set1 = { a = 1; b = 2; }; set2 = { a = 1; b = 2; }; set3 = { a = 1; b = 2; }; set4 = { a = 1; b = 2; }; }")
        (actual
         "{ set1 = { b = 2; }; set2 = { a = 1; }; set3 = { a = 1; b = 2; }; set4 = { a = 1; b = 2; }; }"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-parse-flake-ref.nix)
        (err ("Attr not found" (path ((Ident_attr parseFlakeRef))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path-string-interpolation.nix)
        (err (
          "File \"eval-okay-path-string-interpolation.nix\", line LINE, characters C1-C2:\n9 |   home = ~/${foo};\n             ^\nError: [lexer] unexpected character: '~\n")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path.nix)
        (err ("Attr not found" (path ((Ident_attr path))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-pathexists.nix)
        (err ("Attr not found" (path ((Ident_attr pathExists))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-print.nix)
        (err ("Identifier not bound" (ident trace))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir-symlinked-directory.nix)
        (err ("Attr not found" (path ((Ident_attr readDir))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir.nix)
        (err ("Attr not found" (path ((Ident_attr readDir))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readFileType.nix)
        (err ("Attr not found" (path ((Ident_attr readFileType))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readfile.nix)
        (err ("Attr not found" (path ((Ident_attr readFile))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-redefine-builtin.nix)
        (err ("Attr not found" (path ((Ident_attr tryEval))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match.nix)
        (err ("Identifier not bound" (ident match))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-match2.nix)
        (err ("Attr not found" (path ((Ident_attr match))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regex-split.nix)
        (err ("Identifier not bound" (ident split))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regrettable-rec-attrset-merge.nix)
        (err ("Identifier not bound" (ident c))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-replacestrings.nix)
        (err ("Identifier not bound" (ident replaceStrings))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-search-path.nix)
        (err ("Identifier not bound" (ident isFunction))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-seq.nix)
        (err ("Attr not found" (path ((Ident_attr seq))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-sort.nix)
        (err ("Identifier not bound" (ident sort))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-splitversion.nix)
        (err ("Attr not found" (path ((Ident_attr splitVersion))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-string.nix)
        (err (
          "Cannot do arithmetic on"
          (op +)
          (v1 (Path b))
          (v2 (Path d)))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-strings-as-attrs-names.nix)
        (err ("Attr not found" (path ((Ident_attr getAttr))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring-context.nix)
        (err ("Identifier not bound" (ident getContext))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-substring.nix)
        (err ("Identifier not bound" (ident stringLength))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-symlink-resolution.nix)
        (err (
          Sys_error
          "overlay.nix: No such file or directory")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toJSON-peel.nix)
        (err ("Attr not found" (path ((Ident_attr toJSON))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toString-peel.nix)
        (err (Failure "TODO: import path")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tojson.nix)
        (err ("Attr not found" (path ((Ident_attr toJSON))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml.nix)
        (err ("Attr not found" (path ((Ident_attr toXML))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml2.nix)
        (err ("Attr not found" (path ((Ident_attr toXML))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval-failed-thunk-reeval.nix)
        (err ("Attr not found" (path ((Ident_attr seq))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-tryeval.nix)
        (err ("Attr not found" (path ((Ident_attr tryEval))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-types.nix)
        (err ("Identifier not bound" (ident isFunction))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-default.nix)
        (err (
          "File \"eval-okay-url-literal-default.nix\", line LINE, characters C1-C2:\n2 | http:/example.com\n         ^^\nError: [parser] unexpected token\n")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-warn.nix)
        (err (
          "File \"eval-okay-url-literal-warn.nix\", line LINE, characters C1-C2:\n1 | http:/example.com\n         ^^\nError: [parser] unexpected token\n")))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-versions.nix)
        (err ("Attr not found" (path ((Ident_attr parseDrvName))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation.nix)
        (err ("Attr not found" (path ((Ident_attr warn))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation2.nix)
        (err ("Attr not found" (path ((Ident_attr warn))))))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-zipAttrsWith.nix)
        (err ("Attr not found" (path ((Ident_attr zipAttrsWith))))))
      |}]
  ;;
end
