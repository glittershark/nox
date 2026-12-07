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
  test_parse_and_eval "map (x: x + 1) [ 0 1 2 3 ]";
  [%expect {| [ 1 2 3 4 ] |}]
;;
