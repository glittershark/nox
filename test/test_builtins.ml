open! Core
open! Expect_test_helpers_core

let test_parse_and_eval = Test_eval.test_parse_and_eval

let%expect_test "builtins.substring" =
  test_parse_and_eval {|builtins.substring 0 0 "abc"|};
  [%expect {| "" |}];
  test_parse_and_eval {|builtins.substring 1 100 "abc"|};
  [%expect {| "bc" |}];
  test_parse_and_eval {|builtins.substring 1 (-1) "abc"|};
  [%expect {| "bc" |}];
  test_parse_and_eval {|builtins.substring 3 1 "abc"|};
  [%expect {| "" |}];
  test_parse_and_eval {|builtins.substring 10 1 "abc"|};
  [%expect {| "" |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.substring (-1) 1 "abc"|});
  [%expect {| "negative start position in 'substring'" |}]
;;

let%expect_test "builtins.head" =
  require_does_raise (fun () -> test_parse_and_eval "builtins.head [ ]");
  [%expect {| "'builtins.head' called on an empty list" |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.head 1");
  [%expect {| ("Expected a list, but got:" (Integer 1)) |}]
;;

let%expect_test "map" =
  test_parse_and_eval "map (x: x) [ ]";
  [%expect {| [ ] |}];
  test_parse_and_eval "builtins.map (x: x + 1) [ 0 1 2 3 ]";
  [%expect {| [ 1 2 3 4 ] |}];
  (* Partial application *)
  test_parse_and_eval "let inc = map (x: x + 1); in inc (inc [ 1 2 ])";
  [%expect {| [ 3 4 ] |}];
  (* Mapping a builtin *)
  test_parse_and_eval "map builtins.head [ [ 1 2 ] [ 3 ] ]";
  [%expect {| [ 1 3 ] |}];
  test_parse_and_eval "map (builtins.sub 10) [ 1 2 3 ]";
  [%expect {| [ 9 8 7 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "map (x: x) 1");
  [%expect {| ("Expected a list, but got:" (Integer 1)) |}];
  require_does_raise (fun () ->
    test_parse_and_eval ~compare_against_nix:false "map 1 [ 1 ]");
  [%expect {| "Expected function" |}]
;;

let%expect_test "map doesn't force the elements of its result" =
  test_parse_and_eval "builtins.head (map (x: 1 + x) [ 1 (builtins.head [ ]) ])";
  [%expect {| 2 |}]
;;

let%expect_test "builtins.concatLists" =
  test_parse_and_eval "builtins.concatLists [ ]";
  [%expect {| [ ] |}];
  test_parse_and_eval "builtins.concatLists [ [ ] [ ] ]";
  [%expect {| [ ] |}];
  test_parse_and_eval "builtins.concatLists [ [ 1 2 ] [ ] [ 3 ] [ 4 5 6 ] ]";
  [%expect {| [ 1 2 3 4 5 6 ] |}];
  (* Only one level is flattened *)
  test_parse_and_eval "builtins.concatLists [ [ [ 1 ] [ 2 ] ] [ [ 3 ] ] ]";
  [%expect {| [ [ 1 ] [ 2 ] [ 3 ] ] |}];
  test_parse_and_eval "builtins.concatLists (map (x: [ x (x + 1) ]) [ 1 10 100 ])";
  [%expect {| [ 1 2 10 11 100 101 ] |}];
  (* Elements of the inner lists are not forced *)
  test_parse_and_eval
    "builtins.head (builtins.concatLists [ [ 1 (builtins.head [ ]) ] [ (builtins.head [ \
     ]) ] ])";
  [%expect {| 1 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.concatLists 1");
  [%expect {| ("Expected a list, but got:" (Integer 1)) |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.concatLists [ [ 1 ] 2 ]");
  [%expect {| ("Expected a list, but got:" (Integer 2)) |}]
;;

let%expect_test "builtins.partition" =
  test_parse_and_eval "builtins.partition (x: true) [ ]";
  [%expect {| { right = [ ]; wrong = [ ]; } |}];
  test_parse_and_eval "builtins.partition (x: true) [ 1 2 3 ]";
  [%expect {| { right = [ 1 2 3 ]; wrong = [ ]; } |}];
  test_parse_and_eval "builtins.partition (x: false) [ 1 2 3 ]";
  [%expect {| { right = [ ]; wrong = [ 1 2 3 ]; } |}];
  (* Order is preserved on both sides *)
  test_parse_and_eval
    "builtins.partition (x: builtins.isNull x) [ 1 null 2 null null 3 4 ]";
  [%expect {| { right = [ null null null ]; wrong = [ 1 2 3 4 ]; } |}];
  test_parse_and_eval
    "(builtins.partition (l: builtins.head l == 1) [ [ 1 2 ] [ 3 ] [ 1 ] ]).right";
  [%expect {| [ [ 1 2 ] [ 1 ] ] |}];
  (* Partial application *)
  test_parse_and_eval
    "let nulls = builtins.partition builtins.isNull; in (nulls [ 1 null ]).wrong";
  [%expect {| [ 1 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.partition (x: true) 1");
  [%expect {| ("Expected a list, but got:" (Integer 1)) |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.partition (x: 1) [ 1 ]");
  [%expect {| ("Expected a boolean, but got:" (Integer 1)) |}]
;;
