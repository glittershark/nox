open! Core
open! Expect_test_helpers_core
module Location = Nox.Location

let source name contents =
  Location.Source.create ~file:(This (File_path.Absolute.of_string ("/" ^ name))) contents
;;

let print loc = print_endline (Location.to_string loc)

let%expect_test "locations are in the source they were made with" =
  let a = source "a" "one\ntwo" in
  let empty = source "empty" "" in
  let b = source "b" "x\ny\n" in
  print (Location.create a ~start:4 ~end_:7);
  [%expect {| /a:2:0-2:3 |}];
  (* The end of a source isn't the start of the next one *)
  print (Location.create a ~start:7 ~end_:7);
  [%expect {| /a:2:3-2:3 |}];
  print (Location.create empty ~start:0 ~end_:0);
  [%expect {| /empty:1:0-1:0 |}];
  print (Location.create b ~start:0 ~end_:1);
  [%expect {| /b:1:0-1:1 |}];
  print
    (Location.span
       (Location.create b ~start:0 ~end_:1)
       (Location.create b ~start:2 ~end_:3));
  [%expect {| /b:1:0-2:1 |}];
  let start x = Location.create x ~start:0 ~end_:1 in
  print_s
    [%message
      (Location.same_start (start a) (start b) : bool)
        (Location.same_start (start b) (Location.create b ~start:0 ~end_:3) : bool)];
  [%expect
    {|
    (("Location.same_start (start a) (start b)" false)
     ("Location.same_start (start b) (Location.create b ~start:0 ~end_:3)" true))
    |}]
;;

let%expect_test "no location" =
  print Location.none;
  [%expect {| none |}];
  let a = Location.create (source "a" "one") ~start:0 ~end_:1 in
  print_s
    [%message
      (Location.is_none Location.none : bool)
        (Location.is_none a : bool)
        (Location.is_none (Location.span Location.none a) : bool)
        (Location.file Location.none : File_path.Absolute.t or_null)
        (Location.start_line_and_column Location.none : int * int)];
  [%expect
    {|
    (("Location.is_none Location.none" true)
     ("Location.is_none a"             false)
     ("Location.is_none (Location.span Location.none a)" true)
     ("Location.file Location.none" ())
     ("Location.start_line_and_column Location.none" (1 0)))
    |}]
;;
