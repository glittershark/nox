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
  [%expect
    {|
    error: negative start position in 'substring'
        ┌─ «string»:1:1
      1 │  builtins.substring (-1) 1 "abc"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: negative start position in 'substring'")
    |}]
;;

let%expect_test "builtins.head" =
  require_does_raise (fun () -> test_parse_and_eval "builtins.head [ ]");
  [%expect
    {|
    error: 'builtins.head' called on an empty list
        ┌─ «string»:1:1
      1 │  builtins.head [ ]
        │  ^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: 'builtins.head' called on an empty list")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.head 1");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.head 1
        │  ^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}]
;;

let%expect_test "builtins.lessThan" =
  test_parse_and_eval "builtins.lessThan 1 4";
  [%expect {| true |}];
  test_parse_and_eval "builtins.lessThan 4 1";
  [%expect {| false |}];
  test_parse_and_eval "builtins.lessThan 1 1";
  [%expect {| false |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.lessThan 1 "foo"|});
  [%expect
    {|
    error: cannot compare an integer with a string
        ┌─ «string»:1:1
      1 │  builtins.lessThan 1 "foo"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = values: 1 and "foo"
    (Nox.Diagnostic.Error "1:1: cannot compare an integer with a string")
    |}];
  test_parse_and_eval "builtins.lessThan [1] [4]";
  [%expect {| true |}];
  require_does_raise (fun () ->
    test_parse_and_eval "let f = x: x; in builtins.lessThan f f");
  [%expect
    {|
    error: cannot compare a function with a function; values of that type are incomparable
        ┌─ «string»:1:18
      1 │  let f = x: x; in builtins.lessThan f f
        │                   ^^^^^^^^^^^^^^^^^^^^^
        = values: <lambda> and <lambda>
    (Nox.Diagnostic.Error
     "1:18: cannot compare a function with a function; values of that type are incomparable")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval "builtins.lessThan {x = 1;} { x = 2; }");
  [%expect
    {|
    error: cannot compare a set with a set; values of that type are incomparable
        ┌─ «string»:1:1
      1 │  builtins.lessThan {x = 1;} { x = 2; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = values: { x = 1; } and { x = 2; }
    (Nox.Diagnostic.Error
     "1:1: cannot compare a set with a set; values of that type are incomparable")
    |}]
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
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  map (x: x) 1
        │  ^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval ~compare_against_nix:false "map 1 [ 1 ]");
  [%expect
    {|
    error: attempt to call something which is not a function but an integer
        ┌─ «string»:1:1
      1 │  map 1 [ 1 ]
        │  ^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but an integer")
    |}]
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
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.concatLists 1
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.concatLists [ [ 1 ] 2 ]");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.concatLists [ [ 1 ] 2 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 2
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}]
;;

let%expect_test "builtins.parseDrvName" =
  test_parse_and_eval {|builtins.parseDrvName "hello-2.12.3"|};
  [%expect {| { name = "hello"; version = "2.12.3"; } |}];
  (* The version starts after the first dash that isn't followed by a letter *)
  test_parse_and_eval {|builtins.parseDrvName "gtk-doc-1.33.2-rc1"|};
  [%expect {| { name = "gtk-doc"; version = "1.33.2-rc1"; } |}];
  test_parse_and_eval {|builtins.parseDrvName "foo-_bar"|};
  [%expect {| { name = "foo"; version = "_bar"; } |}];
  (* No version *)
  test_parse_and_eval {|builtins.parseDrvName "hello"|};
  [%expect {| { name = "hello"; version = ""; } |}];
  test_parse_and_eval {|builtins.parseDrvName "hello-world"|};
  [%expect {| { name = "hello-world"; version = ""; } |}];
  test_parse_and_eval {|builtins.parseDrvName ""|};
  [%expect {| { name = ""; version = ""; } |}];
  (* A dash at the end doesn't start a version *)
  test_parse_and_eval {|builtins.parseDrvName "hello-"|};
  [%expect {| { name = "hello-"; version = ""; } |}];
  test_parse_and_eval {|builtins.parseDrvName "hello--"|};
  [%expect {| { name = "hello"; version = "-"; } |}];
  (* An empty name *)
  test_parse_and_eval {|builtins.parseDrvName "-1.0"|};
  [%expect {| { name = ""; version = "1.0"; } |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.parseDrvName 1|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.parseDrvName 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}]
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
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.partition (x: true) 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.partition (x: 1) [ 1 ]");
  [%expect
    {|
    error: expected a Boolean but found an integer
        ┌─ «string»:1:1
      1 │  builtins.partition (x: 1) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a Boolean but found an integer")
    |}]
;;

let%expect_test "builtins.genList" =
  test_parse_and_eval "builtins.genList (x: x) 0";
  [%expect {| [ ] |}];
  test_parse_and_eval "builtins.genList (x: x) 5";
  [%expect {| [ 0 1 2 3 4 ] |}];
  test_parse_and_eval "builtins.genList (x: x * x) 4";
  [%expect {| [ 0 1 4 9 ] |}];
  test_parse_and_eval "builtins.genList (x: [ x ]) 3";
  [%expect {| [ [ 0 ] [ 1 ] [ 2 ] ] |}];
  (* Builtins and partially-applied functions *)
  test_parse_and_eval "builtins.genList (builtins.sub 10) 3";
  [%expect {| [ 10 9 8 ] |}];
  test_parse_and_eval "builtins.genList ((x: y: x + y) 100) 3";
  [%expect {| [ 100 101 102 ] |}];
  (* Partial application of genList itself *)
  test_parse_and_eval "let gen = builtins.genList (x: x + 1); in gen 3";
  [%expect {| [ 1 2 3 ] |}];
  (* Large lists *)
  test_parse_and_eval
    "let l = builtins.genList (x: x) 10000; in builtins.head (builtins.partition (x: x \
     >= 9999) l).right";
  [%expect {| 9999 |}];
  (* Composes with other list builtins *)
  test_parse_and_eval "builtins.concatLists (builtins.genList (x: [ x x ]) 3)";
  [%expect {| [ 0 0 1 1 2 2 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.genList (x: x) (-1)");
  [%expect
    {|
    error: cannot create list of size -1
        ┌─ «string»:1:1
      1 │  builtins.genList (x: x) (-1)
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot create list of size -1")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.genList (x: x) "a"|});
  [%expect
    {|
    error: expected an integer but found a string
        ┌─ «string»:1:1
      1 │  builtins.genList (x: x) "a"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: "a"
    (Nox.Diagnostic.Error "1:1: expected an integer but found a string")
    |}];
  (* The function is checked even if the list is empty *)
  require_does_raise (fun () -> test_parse_and_eval "builtins.genList 1 0");
  [%expect
    {|
    [ ]
    ("nix-instantiate failed"
      (expr "builtins.genList 1 0")
      (err (Exit_non_zero 1))
      (stderr
       "error:\n       \226\128\166 while calling the 'genList' builtin\n         at \194\171string\194\187:1:1:\n            1| builtins.genList 1 0\n             | ^\n\n       \226\128\166 while evaluating the first argument passed to builtins.genList\n\n       error: expected a function but found an integer: 1\n"))
    |}];
  (* The length's error takes precedence over the function's *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.genList (builtins.head [ ]) "a"|});
  [%expect
    {|
    error: expected an integer but found a string
        ┌─ «string»:1:1
      1 │  builtins.genList (builtins.head [ ]) "a"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: "a"
    (Nox.Diagnostic.Error "1:1: expected an integer but found a string")
    |}]
;;

let%expect_test "genList doesn't force the elements of its result" =
  test_parse_and_eval "builtins.head (builtins.genList (x: assert x == 0; x) 3)";
  [%expect {| 0 |}];
  test_parse_and_eval
    "builtins.head (builtins.genList (x: if x == 0 then 7 else builtins.head [ ]) 2)";
  [%expect {| 7 |}];
  require_does_raise (fun () ->
    test_parse_and_eval "builtins.genList (x: assert x == 0; x) 3");
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:29
      1 │  builtins.genList (x: assert x == 0; x) 3
        │                              ^^^^^^
    (Nox.Diagnostic.Error "1:29: assertion failed")
    |}]
;;

let%expect_test "builtins.concatStringsSep" =
  test_parse_and_eval {|builtins.concatStringsSep ", " [ ]|};
  [%expect {| "" |}];
  test_parse_and_eval {|builtins.concatStringsSep ", " [ "foo" ]|};
  [%expect {| "foo" |}];
  test_parse_and_eval {|builtins.concatStringsSep ", " [ "foo" "bar" "xyzzy" ]|};
  [%expect {| "foo, bar, xyzzy" |}];
  test_parse_and_eval {|builtins.concatStringsSep "" [ "foo" "bar" "xyzzy" ]|};
  [%expect {| "foobarxyzzy" |}];
  test_parse_and_eval {|builtins.concatStringsSep "-" [ "" "" "" ]|};
  [%expect {| "--" |}];
  (* Elements are forced *)
  test_parse_and_eval {|builtins.concatStringsSep "/" (map (x: "a${x}") [ "b" "c" ])|};
  [%expect {| "ab/ac" |}];
  test_parse_and_eval
    {|let sep = "+"; in builtins.concatStringsSep "${sep}${sep}" [ "a" "b" ]|};
  [%expect {| "a++b" |}];
  (* Large lists *)
  test_parse_and_eval
    {|builtins.substring 19990 100 (builtins.concatStringsSep "," (builtins.genList (x: "x") 10000))|};
  [%expect {| "x,x,x,x,x" |}];
  (* Partial application *)
  test_parse_and_eval {|let join = builtins.concatStringsSep " "; in join [ "a" "b" ]|};
  [%expect {| "a b" |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.concatStringsSep 1 { }|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.concatStringsSep 1 { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.concatStringsSep "foo" { }|});
  [%expect
    {|
    error: expected a list but found a set
        ┌─ «string»:1:1
      1 │  builtins.concatStringsSep "foo" { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:1: expected a list but found a set")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.concatStringsSep "foo" [ "a" (assert false; "b") ]|});
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:47
      1 │  builtins.concatStringsSep "foo" [ "a" (assert false; "b") ]
        │                                                ^^^^^
    (Nox.Diagnostic.Error "1:47: assertion failed")
    |}]
;;

let%expect_test "toString" =
  test_parse_and_eval {|toString "foo"|};
  [%expect {| "foo" |}];
  test_parse_and_eval {|builtins.toString "foo"|};
  [%expect {| "foo" |}];
  test_parse_and_eval "toString 42";
  [%expect {| "42" |}];
  test_parse_and_eval "toString (-42)";
  [%expect {| "-42" |}];
  test_parse_and_eval "toString 1.5";
  [%expect {| "1.500000" |}];
  test_parse_and_eval "toString 0.1";
  [%expect {| "0.100000" |}];
  test_parse_and_eval "toString 123456.789";
  [%expect {| "123456.789000" |}];
  test_parse_and_eval "toString true";
  [%expect {| "1" |}];
  test_parse_and_eval "toString false";
  [%expect {| "" |}];
  test_parse_and_eval "toString null";
  [%expect {| "" |}];
  test_parse_and_eval "toString /foo/bar";
  [%expect {| "/foo/bar" |}]
;;

let%expect_test "toString of lists" =
  test_parse_and_eval "toString [ ]";
  [%expect {| "" |}];
  test_parse_and_eval {|toString [ 1 "a" true false null 1.5 ]|};
  [%expect {| "1 a 1   1.500000" |}];
  test_parse_and_eval "toString [ [ 1 2 ] [ 3 ] ]";
  [%expect {| "1 2 3" |}];
  (* No space is added after an empty list *)
  test_parse_and_eval "toString [ 1 [ ] 2 [ ] ]";
  [%expect {| "1 2 " |}];
  test_parse_and_eval "toString [ [ ] [ ] [ ] ]";
  [%expect {| "" |}];
  (* ...but is added after other elements that are empty strings *)
  test_parse_and_eval {|toString [ "" null false "" ]|};
  [%expect {| "   " |}];
  (* ...including a list that isn't empty, but is an empty string *)
  test_parse_and_eval "toString [ [ [ ] ] 1 ]";
  [%expect {| " 1" |}];
  test_parse_and_eval "toString [ 1 [ ] ]";
  [%expect {| "1 " |}];
  test_parse_and_eval "toString (builtins.genList (x: x) 10)";
  [%expect {| "0 1 2 3 4 5 6 7 8 9" |}];
  require_does_raise (fun () -> test_parse_and_eval "toString [ 1 { } ]");
  [%expect
    {|
    error: cannot coerce a set to a string
        ┌─ «string»:1:1
      1 │  toString [ 1 { } ]
        │  ^^^^^^^^^^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:1: cannot coerce a set to a string")
    |}]
;;

let%expect_test "toString of attrsets" =
  test_parse_and_eval {|toString { __toString = self: "hello"; }|};
  [%expect {| "hello" |}];
  (* [__toString] is passed the attrset itself *)
  test_parse_and_eval {|toString { x = "a"; __toString = self: self.x + "b"; }|};
  [%expect {| "ab" |}];
  (* The result of [__toString] is coerced too *)
  test_parse_and_eval "toString { __toString = self: 42; }";
  [%expect {| "42" |}];
  test_parse_and_eval "toString { __toString = self: { __toString = self: [ 1 2 ]; }; }";
  [%expect {| "1 2" |}];
  test_parse_and_eval {|toString { outPath = "/some/path"; }|};
  [%expect {| "/some/path" |}];
  test_parse_and_eval "toString { outPath = { outPath = 4; }; }";
  [%expect {| "4" |}];
  (* [__toString] takes precedence over [outPath] *)
  test_parse_and_eval {|toString { outPath = "a"; __toString = self: "b"; }|};
  [%expect {| "b" |}];
  test_parse_and_eval ~compare_against_nix:false "toString { __toString = self: ./foo; }";
  [%expect {| "/eval/directory/foo" |}];
  require_does_raise (fun () -> test_parse_and_eval "toString { a = 1; }");
  [%expect
    {|
    error: cannot coerce a set to a string
        ┌─ «string»:1:1
      1 │  toString { a = 1; }
        │  ^^^^^^^^^^^^^^^^^^^
        = value: { a = 1; }
    (Nox.Diagnostic.Error "1:1: cannot coerce a set to a string")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|toString { __toString = "not a function"; }|});
  [%expect
    {|
    error: attempt to call something which is not a function but a string
        ┌─ «string»:1:1
      1 │  toString { __toString = "not a function"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: "not a function"
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but a string")
    |}]
;;

let%expect_test "toString errors" =
  require_does_raise (fun () -> test_parse_and_eval "toString (x: x)");
  [%expect
    {|
    error: cannot coerce a function to a string
        ┌─ «string»:1:1
      1 │  toString (x: x)
        │  ^^^^^^^^^^^^^^^
        = value: <lambda>
    (Nox.Diagnostic.Error "1:1: cannot coerce a function to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "toString builtins.head");
  [%expect
    {|
    error: cannot coerce a function to a string
        ┌─ «string»:1:1
      1 │  toString builtins.head
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: «primop head»
    (Nox.Diagnostic.Error "1:1: cannot coerce a function to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "toString (assert false; 1)");
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:18
      1 │  toString (assert false; 1)
        │                   ^^^^^
    (Nox.Diagnostic.Error "1:18: assertion failed")
    |}]
;;

let%expect_test "string interpolation uses weak coercion" =
  test_parse_and_eval {|"${{ __toString = self: "x"; }}"|};
  [%expect {| "x" |}];
  test_parse_and_eval {|"${{ outPath = "x"; }}"|};
  [%expect {| "x" |}];
  require_does_raise (fun () -> test_parse_and_eval {|"${1}"|});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:4
      1 │  "${1}"
        │     ^
        = value: 1
    (Nox.Diagnostic.Error "1:4: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|"${[ "a" ]}"|});
  [%expect
    {|
    error: cannot coerce a list to a string
        ┌─ «string»:1:4
      1 │  "${[ "a" ]}"
        │     ^^^^^^^
        = value: [ «thunk» ]
    (Nox.Diagnostic.Error "1:4: cannot coerce a list to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|"${{ __toString = self: null; }}"|});
  [%expect
    {|
    error: cannot coerce null to a string
        ┌─ «string»:1:4
      1 │  "${{ __toString = self: null; }}"
        │     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: null
    (Nox.Diagnostic.Error "1:4: cannot coerce null to a string")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.concatStringsSep "," [ "a" 1 ]|});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:1
      1 │  builtins.concatStringsSep "," [ "a" 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: cannot coerce an integer to a string")
    |}]
;;

let%expect_test "builtins.langVersion" =
  (* Not compared against nix, since that depends on which version is installed *)
  test_parse_and_eval ~compare_against_nix:false "builtins.langVersion";
  [%expect {| 6 |}];
  test_parse_and_eval ~compare_against_nix:false "builtins.langVersion >= 5";
  [%expect {| true |}];
  (* It's only available under [builtins] *)
  require_does_raise (fun () -> test_parse_and_eval "langVersion");
  [%expect
    {|
    error: undefined variable 'langVersion'
        ┌─ «string»:1:1
      1 │  langVersion
        │  ^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'langVersion'")
    |}]
;;

let%expect_test "builtins.nixVersion" =
  (* Not compared against nix, since that depends on which version is installed *)
  test_parse_and_eval ~compare_against_nix:false "builtins.nixVersion";
  [%expect {| "2.34.9" |}];
  (* It's only available under [builtins] *)
  require_does_raise (fun () -> test_parse_and_eval "nixVersion");
  [%expect
    {|
    error: undefined variable 'nixVersion'
        ┌─ «string»:1:1
      1 │  nixVersion
        │  ^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'nixVersion'")
    |}]
;;

let%expect_test "builtins.compareVersions" =
  let test v1 v2 =
    test_parse_and_eval
      [%string
        {|[ (builtins.compareVersions "%{v1}" "%{v2}") (builtins.compareVersions "%{v2}" "%{v1}") ]|}]
  in
  test "1.0" "2.3";
  [%expect {| [ -1 1 ] |}];
  test "2.1" "2.3";
  [%expect {| [ -1 1 ] |}];
  test "2.3" "2.3";
  [%expect {| [ 0 0 ] |}];
  test "2.5" "2.3";
  [%expect {| [ 1 -1 ] |}];
  test "3.1" "2.3";
  [%expect {| [ 1 -1 ] |}];
  test "2.3.1" "2.3";
  [%expect {| [ 1 -1 ] |}];
  test "2.10" "2.9";
  [%expect {| [ 1 -1 ] |}];
  (* Non-numeric components sort before numeric ones *)
  test "2.3.1" "2.3a";
  [%expect {| [ 1 -1 ] |}];
  (* ...and "pre" sorts before everything *)
  test "2.3pre1" "2.3";
  [%expect {| [ -1 1 ] |}];
  test "2.3pre3" "2.3pre12";
  [%expect {| [ -1 1 ] |}];
  test "2.3pre1" "2.3c";
  [%expect {| [ -1 1 ] |}];
  test "2.3pre1" "2.3q";
  [%expect {| [ -1 1 ] |}];
  test "2.3a" "2.3c";
  [%expect {| [ -1 1 ] |}];
  test "1.0-rc1" "1.0";
  [%expect {| [ 1 -1 ] |}];
  (* A missing component sorts before a number *)
  test "1" "1.0";
  [%expect {| [ -1 1 ] |}];
  test "" "";
  [%expect {| [ 0 0 ] |}];
  test "" "1";
  [%expect {| [ -1 1 ] |}];
  test "" "a";
  [%expect {| [ -1 1 ] |}];
  (* Separators are interchangeable, and repeated ones are skipped *)
  test "1.2" "1-2";
  [%expect {| [ 0 0 ] |}];
  test "1..2" "1.2";
  [%expect {| [ 0 0 ] |}];
  test "1.2" "1.2.";
  [%expect {| [ 0 0 ] |}];
  (* Numbers too big for a C++ int are compared as strings *)
  test "9999999999" "2";
  [%expect {| [ -1 1 ] |}];
  test "2147483647" "2147483646";
  [%expect {| [ 1 -1 ] |}];
  test "2147483648" "2147483647";
  [%expect {| [ -1 1 ] |}];
  test "007" "7";
  [%expect {| [ 0 0 ] |}];
  (* Partial application *)
  test_parse_and_eval {|map (builtins.compareVersions "1.5") [ "1.4" "1.5" "1.6" ]|};
  [%expect {| [ 1 0 -1 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.compareVersions 1 { }");
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.compareVersions 1 { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.compareVersions "abd" { }|});
  [%expect
    {|
    error: expected a string but found a set
        ┌─ «string»:1:1
      1 │  builtins.compareVersions "abd" { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:1: expected a string but found a set")
    |}];
  (* Strings aren't coerced *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.compareVersions "1" { outPath = "1"; }|});
  [%expect
    {|
    error: expected a string but found a set
        ┌─ «string»:1:1
      1 │  builtins.compareVersions "1" { outPath = "1"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: { outPath = «thunk»; }
    (Nox.Diagnostic.Error "1:1: expected a string but found a set")
    |}]
;;

let%expect_test "type checks" =
  (* One value of each type, and the things that are easy to mistake for them *)
  let test_check check =
    test_parse_and_eval
      [%string
        {|builtins.mapAttrs (_: builtins.%{check}) {
            null = null;
            bool = true;
            int = 1;
            float = 1.0;
            string = "s";
            path = /foo;
            attrs = { };
            functor = { __functor = self: x: x; };
            list = [ ];
            lambda = x: x;
            builtin = builtins.map;
            partial = builtins.map (x: x);
          }|}]
  in
  test_check "isAttrs";
  [%expect
    {| { attrs = true; bool = false; builtin = false; float = false; functor = true; int = false; lambda = false; list = false; null = false; partial = false; path = false; string = false; } |}];
  test_check "isBool";
  [%expect
    {| { attrs = false; bool = true; builtin = false; float = false; functor = false; int = false; lambda = false; list = false; null = false; partial = false; path = false; string = false; } |}];
  test_check "isFloat";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = true; functor = false; int = false; lambda = false; list = false; null = false; partial = false; path = false; string = false; } |}];
  test_check "isFunction";
  [%expect
    {| { attrs = false; bool = false; builtin = true; float = false; functor = false; int = false; lambda = true; list = false; null = false; partial = true; path = false; string = false; } |}];
  test_check "isInt";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = false; functor = false; int = true; lambda = false; list = false; null = false; partial = false; path = false; string = false; } |}];
  test_check "isList";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = false; functor = false; int = false; lambda = false; list = true; null = false; partial = false; path = false; string = false; } |}];
  test_check "isNull";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = false; functor = false; int = false; lambda = false; list = false; null = true; partial = false; path = false; string = false; } |}];
  test_check "isPath";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = false; functor = false; int = false; lambda = false; list = false; null = false; partial = false; path = true; string = false; } |}];
  test_check "isString";
  [%expect
    {| { attrs = false; bool = false; builtin = false; float = false; functor = false; int = false; lambda = false; list = false; null = false; partial = false; path = false; string = true; } |}];
  (* The argument is forced *)
  test_parse_and_eval "builtins.isInt (let x = 1; in x)";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.isInt (throw "x")|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:17
      1 │  builtins.isInt (throw "x")
        │                  ^^^^^^^^^
        = x
    (Nox.Diagnostic.Error "1:17: an error was thrown with the following message")
    |}];
  (* Only isNull is in scope without [builtins.] *)
  test_parse_and_eval "isNull null";
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval "isInt 1");
  [%expect
    {|
    error: undefined variable 'isInt'
        ┌─ «string»:1:1
      1 │  isInt 1
        │  ^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'isInt'")
    |}]
;;

let%expect_test "throw" =
  require_does_raise (fun () -> test_parse_and_eval {|throw "oh no"|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:1
      1 │  throw "oh no"
        │  ^^^^^^^^^^^^^
        = oh no
    (Nox.Diagnostic.Error "1:1: an error was thrown with the following message")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.throw "line one\nline two"|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:1
      1 │  builtins.throw "line one\nline two"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = line one
          line two
    (Nox.Diagnostic.Error "1:1: an error was thrown with the following message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|throw { }|});
  [%expect
    {|
    error: cannot coerce a set to a string
        ┌─ «string»:1:1
      1 │  throw { }
        │  ^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:1: cannot coerce a set to a string")
    |}]
;;

let%expect_test "builtins.tryEval" =
  test_parse_and_eval "builtins.tryEval 1";
  [%expect {| { success = true; value = 1; } |}];
  test_parse_and_eval {|builtins.tryEval (throw "oh no")|};
  [%expect {| { success = false; value = false; } |}];
  test_parse_and_eval "builtins.tryEval (assert false; 1)";
  [%expect {| { success = false; value = false; } |}];
  (* Errors from anywhere in the evaluation are caught *)
  test_parse_and_eval {|builtins.tryEval (1 + throw "oh no")|};
  [%expect {| { success = false; value = false; } |}];
  test_parse_and_eval {|builtins.tryEval (builtins.head [ (throw "oh no") ])|};
  [%expect {| { success = false; value = false; } |}];
  test_parse_and_eval {|builtins.tryEval (let x = throw "oh no"; in x)|};
  [%expect {| { success = false; value = false; } |}];
  (* The argument is only evaluated to weak head normal form *)
  test_parse_and_eval {|(builtins.tryEval [ (throw "oh no") ]).success|};
  [%expect {| true |}];
  test_parse_and_eval {|(builtins.tryEval { a = throw "oh no"; }).success|};
  [%expect {| true |}];
  (* Nested *)
  test_parse_and_eval {|builtins.tryEval (builtins.tryEval (throw "oh no"))|};
  [%expect {| { success = true; value = { success = false; value = false; }; } |}];
  (* Partial application *)
  test_parse_and_eval {|map builtins.tryEval [ 1 (throw "oh no") ]|};
  [%expect {| [ { success = true; value = 1; } { success = false; value = false; } ] |}];
  (* Other errors aren't caught *)
  require_does_raise (fun () -> test_parse_and_eval {|builtins.tryEval (abort "oh no")|});
  [%expect
    {|
    error: evaluation aborted with the following error message
        ┌─ «string»:1:19
      1 │  builtins.tryEval (abort "oh no")
        │                    ^^^^^^^^^^^^^
        = oh no
    (Nox.Diagnostic.Error
     "1:19: evaluation aborted with the following error message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.tryEval (1 + "a")|});
  [%expect
    {|
    error: cannot add a string to an integer
        ┌─ «string»:1:19
      1 │  builtins.tryEval (1 + "a")
        │                    ^^^^^^^
    (Nox.Diagnostic.Error "1:19: cannot add a string to an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.tryEval { }.a");
  [%expect
    {|
    error: attribute 'a' missing
        ┌─ «string»:1:22
      1 │  builtins.tryEval { }.a
        │                       ^
    (Nox.Diagnostic.Error "1:22: attribute 'a' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval "builtins.tryEval (builtins.head [ ])");
  [%expect
    {|
    error: 'builtins.head' called on an empty list
        ┌─ «string»:1:19
      1 │  builtins.tryEval (builtins.head [ ])
        │                    ^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:19: 'builtins.head' called on an empty list")
    |}]
;;

let%expect_test "builtins.all" =
  test_parse_and_eval "builtins.all (x: x > 1) [ 2 3 ]";
  [%expect {| true |}];
  test_parse_and_eval "builtins.all (x: x > 1) [ ]";
  [%expect {| true |}];
  (* Elements after the first false aren't evaluated *)
  test_parse_and_eval {|builtins.all (x: x > 1) [ 2 1 (throw "later") ]|};
  [%expect {| false |}];
  test_parse_and_eval {|builtins.all (x: x) [ false (throw "later") ]|};
  [%expect {| false |}];
  (* Partial application *)
  test_parse_and_eval "let allTrue = builtins.all (x: x); in allTrue [ true true ]";
  [%expect {| true |}];
  test_parse_and_eval "builtins.all builtins.isList [ [ ] [ 1 ] ]";
  [%expect {| true |}];
  (* The function is checked even if the list is empty *)
  require_does_raise (fun () -> test_parse_and_eval "builtins.all 1 [ ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.all 1 [ ]
        │  ^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.all (x: x) 1");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.all (x: x) 1
        │  ^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.all (x: 1) [ 1 ]");
  [%expect
    {|
    error: expected a Boolean but found an integer
        ┌─ «string»:1:1
      1 │  builtins.all (x: 1) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a Boolean but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.all (x: x) [ true (throw "x") ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:29
      1 │  builtins.all (x: x) [ true (throw "x") ]
        │                              ^^^^^^^^^
        = x
    (Nox.Diagnostic.Error "1:29: an error was thrown with the following message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "all (x: true) [ ]");
  [%expect
    {|
    error: undefined variable 'all'
        ┌─ «string»:1:1
      1 │  all (x: true) [ ]
        │  ^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'all'")
    |}]
;;

let%expect_test "builtins.any" =
  test_parse_and_eval "builtins.any (x: x > 1) [ 0 1 ]";
  [%expect {| false |}];
  test_parse_and_eval "builtins.any (x: x > 1) [ ]";
  [%expect {| false |}];
  (* Elements after the first true aren't evaluated *)
  test_parse_and_eval {|builtins.any (x: x > 1) [ 0 2 (throw "later") ]|};
  [%expect {| true |}];
  test_parse_and_eval {|builtins.any (x: x) [ true (throw "later") ]|};
  [%expect {| true |}];
  (* Partial application *)
  test_parse_and_eval "let anyTrue = builtins.any (x: x); in anyTrue [ false true ]";
  [%expect {| true |}];
  test_parse_and_eval "builtins.any builtins.isList [ 1 [ ] ]";
  [%expect {| true |}];
  (* The function is checked even if the list is empty *)
  require_does_raise (fun () -> test_parse_and_eval "builtins.any 1 [ ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.any 1 [ ]
        │  ^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.any (x: x) 1");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.any (x: x) 1
        │  ^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.any (x: 1) [ 1 ]");
  [%expect
    {|
    error: expected a Boolean but found an integer
        ┌─ «string»:1:1
      1 │  builtins.any (x: 1) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a Boolean but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.any (x: x) [ false (throw "x") ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:30
      1 │  builtins.any (x: x) [ false (throw "x") ]
        │                               ^^^^^^^^^
        = x
    (Nox.Diagnostic.Error "1:30: an error was thrown with the following message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "any (x: true) [ ]");
  [%expect
    {|
    error: undefined variable 'any'
        ┌─ «string»:1:1
      1 │  any (x: true) [ ]
        │  ^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'any'")
    |}]
;;

let%expect_test "builtins.mapAttrs" =
  test_parse_and_eval {|builtins.mapAttrs (n: v: n + toString v) { a = 1; b = 2; }|};
  [%expect {| { a = "a1"; b = "b2"; } |}];
  test_parse_and_eval "builtins.mapAttrs (n: v: v) { }";
  [%expect {| { } |}];
  (* The function is only called for the values that are used *)
  test_parse_and_eval {|(builtins.mapAttrs (n: v: v + 1) { a = throw "x"; b = 2; }).b|};
  [%expect {| 3 |}];
  test_parse_and_eval {|builtins.mapAttrs (n: v: throw "x") { a = 1; } ? a|};
  [%expect {| true |}];
  test_parse_and_eval "builtins.mapAttrs 1 { }";
  [%expect {| { } |}];
  (* Partial application *)
  test_parse_and_eval "let inc = builtins.mapAttrs (n: v: v + 1); in inc (inc { a = 1; })";
  [%expect {| { a = 3; } |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.mapAttrs (n: v: v) 1");
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.mapAttrs (n: v: v) 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.mapAttrs 1 { a = 1; }");
  [%expect
    {|
    error: attempt to call something which is not a function but an integer
        ┌─ «string»:1:1
      1 │  builtins.mapAttrs 1 { a = 1; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "mapAttrs (n: v: v) { }");
  [%expect
    {|
    error: undefined variable 'mapAttrs'
        ┌─ «string»:1:1
      1 │  mapAttrs (n: v: v) { }
        │  ^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'mapAttrs'")
    |}]
;;

let%expect_test "builtins.length" =
  test_parse_and_eval "builtins.length [ ]";
  [%expect {| 0 |}];
  test_parse_and_eval "builtins.length [ 1 2 3 ]";
  [%expect {| 3 |}];
  (* The elements aren't forced *)
  test_parse_and_eval {|builtins.length [ (throw "a") (abort "b") ]|};
  [%expect {| 2 |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.length "abc"|});
  [%expect
    {|
    error: expected a list but found a string
        ┌─ «string»:1:1
      1 │  builtins.length "abc"
        │  ^^^^^^^^^^^^^^^^^^^^^
        = value: "abc"
    (Nox.Diagnostic.Error "1:1: expected a list but found a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "length [ 1 ]");
  [%expect
    {|
    error: undefined variable 'length'
        ┌─ «string»:1:1
      1 │  length [ 1 ]
        │  ^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'length'")
    |}]
;;

let%expect_test "builtins.filter" =
  test_parse_and_eval "builtins.filter (x: x > 1) [ 1 2 3 ]";
  [%expect {| [ 2 3 ] |}];
  test_parse_and_eval "builtins.filter (x: x) [ true false ]";
  [%expect {| [ true ] |}];
  (* The function isn't checked when the list is empty *)
  test_parse_and_eval "builtins.filter 1 [ ]";
  [%expect {| [ ] |}];
  test_parse_and_eval {|builtins.filter (throw "f") [ ]|};
  [%expect {| [ ] |}];
  (* The elements aren't forced by filter itself *)
  test_parse_and_eval {|builtins.length (builtins.filter (x: true) [ (throw "a") ])|};
  [%expect {| 1 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.filter (x: 1) [ 1 ]");
  [%expect
    {|
    error: expected a Boolean but found an integer
        ┌─ «string»:1:1
      1 │  builtins.filter (x: 1) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a Boolean but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.filter (x: true) 1");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.filter (x: true) 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.filter 1 [ 1 ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.filter 1 [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "filter (x: true) [ ]");
  [%expect
    {|
    error: undefined variable 'filter'
        ┌─ «string»:1:1
      1 │  filter (x: true) [ ]
        │  ^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'filter'")
    |}]
;;

let%expect_test "builtins.deepSeq" =
  test_parse_and_eval "builtins.deepSeq 1 2";
  [%expect {| 2 |}];
  (* Unlike [seq], values in lists and attrsets are forced, however deep *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.deepSeq [ (throw "a") ] 2|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:21
      1 │  builtins.deepSeq [ (throw "a") ] 2
        │                      ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:21: an error was thrown with the following message")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.deepSeq { a.b = [ 1 (throw "a") ]; } 2|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:31
      1 │  builtins.deepSeq { a.b = [ 1 (throw "a") ]; } 2
        │                                ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:31: an error was thrown with the following message")
    |}];
  test_parse_and_eval {|builtins.deepSeq { a.b = [ 1 { c = 2; } ]; } 3|};
  [%expect {| 3 |}];
  (* Functions aren't called *)
  test_parse_and_eval {|builtins.deepSeq { f = x: throw "a"; } 1|};
  [%expect {| 1 |}];
  (* The second argument is returned as it is *)
  test_parse_and_eval {|(builtins.deepSeq 1 { a = throw "b"; c = 3; }).c|};
  [%expect {| 3 |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.deepSeq 1 (throw "b")|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:21
      1 │  builtins.deepSeq 1 (throw "b")
        │                      ^^^^^^^^^
        = b
    (Nox.Diagnostic.Error "1:21: an error was thrown with the following message")
    |}];
  (* Cyclic values terminate *)
  test_parse_and_eval {|let x = { a = x; b = [ x ]; }; in builtins.deepSeq x 1|};
  [%expect {| 1 |}];
  test_parse_and_eval {|let x = rec { a = { b = a; }; }; in builtins.deepSeq x 1|};
  [%expect {| 1 |}];
  (* A value that failed to be forced fails again *)
  test_parse_and_eval
    {|let x = { a = throw "a"; }; in [ (builtins.tryEval (builtins.deepSeq x 1)) (builtins.tryEval (builtins.deepSeq x 2)) ]|};
  [%expect
    {| [ { success = false; value = false; } { success = false; value = false; } ] |}];
  (* Including a part of a cycle whose other parts fail. [x.y] reaches the error through
     [x], even though forcing [x.y] from [x] stopped at [x]. *)
  test_parse_and_eval
    {|let x = { y = { inherit x; }; z = throw "z"; }; in [ (builtins.tryEval (builtins.deepSeq x 1)) (builtins.tryEval (builtins.deepSeq x.y 2)) ]|};
  [%expect
    {| [ { success = false; value = false; } { success = false; value = false; } ] |}];
  (* Partial application doesn't evaluate anything *)
  test_parse_and_eval {|let f = builtins.deepSeq (throw "a"); in 1|};
  [%expect {| 1 |}]
;;

let%expect_test "builtins.seq" =
  test_parse_and_eval "builtins.seq 1 2";
  [%expect {| 2 |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.seq (throw "a") 2|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:15
      1 │  builtins.seq (throw "a") 2
        │                ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:15: an error was thrown with the following message")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.seq (let x = throw "a"; in x) 2|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:23
      1 │  builtins.seq (let x = throw "a"; in x) 2
        │                        ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:23: an error was thrown with the following message")
    |}];
  (* The first argument is only evaluated to weak head normal form *)
  test_parse_and_eval {|builtins.seq [ (throw "a") ] 2|};
  [%expect {| 2 |}];
  test_parse_and_eval {|builtins.seq { a = throw "a"; } 2|};
  [%expect {| 2 |}];
  (* The second argument is returned as it is *)
  test_parse_and_eval {|(builtins.seq 1 { a = throw "b"; c = 3; }).c|};
  [%expect {| 3 |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.seq 1 (throw "b")|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:17
      1 │  builtins.seq 1 (throw "b")
        │                  ^^^^^^^^^
        = b
    (Nox.Diagnostic.Error "1:17: an error was thrown with the following message")
    |}];
  test_parse_and_eval {|builtins.tryEval (builtins.seq 1 (throw "b"))|};
  [%expect {| { success = false; value = false; } |}];
  (* Partial application doesn't evaluate anything *)
  test_parse_and_eval {|let f = builtins.seq (throw "a"); in 1|};
  [%expect {| 1 |}];
  require_does_raise (fun () -> test_parse_and_eval "seq 1 2");
  [%expect
    {|
    error: undefined variable 'seq'
        ┌─ «string»:1:1
      1 │  seq 1 2
        │  ^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'seq'")
    |}]
;;

let%expect_test "builtins.split" =
  test_parse_and_eval {|builtins.split "(a)b" "abc"|};
  [%expect {| [ "" [ "a" ] "c" ] |}];
  test_parse_and_eval {|builtins.split "([ac])" "abc"|};
  [%expect {| [ "" [ "a" ] "b" [ "c" ] "" ] |}];
  (* Groups that don't participate in a match are null *)
  test_parse_and_eval {|builtins.split "(a)|(c)" "abc"|};
  [%expect {| [ "" [ "a" null ] "b" [ null "c" ] "" ] |}];
  test_parse_and_eval {|builtins.split "([[:upper:]]+)" " FOO "|};
  [%expect {| [ " " [ "FOO" ] " " ] |}];
  test_parse_and_eval {|builtins.split "," "a,b,,c,"|};
  [%expect {| [ "a" [ ] "b" [ ] "" [ ] "c" [ ] "" ] |}];
  (* No match *)
  test_parse_and_eval {|builtins.split "x" "abc"|};
  [%expect {| [ "abc" ] |}];
  test_parse_and_eval {|builtins.split "x" ""|};
  [%expect {| [ "" ] |}];
  (* Empty matches *)
  test_parse_and_eval {|builtins.split "" "ab"|};
  [%expect {| [ "" [ ] "a" [ ] "b" [ ] "" ] |}];
  test_parse_and_eval {|builtins.split "a*" "baaac"|};
  [%expect {| [ "" [ ] "b" [ ] "" [ ] "c" [ ] "" ] |}];
  test_parse_and_eval {|builtins.split "(a*)" "ab"|};
  [%expect {| [ "" [ "a" ] "" [ "" ] "b" [ "" ] "" ] |}];
  (* The longest match is taken, but its groups are the first way of matching it *)
  test_parse_and_eval {|builtins.split "a|ab" "abab"|};
  [%expect {| [ "" [ ] "" [ ] "" ] |}];
  test_parse_and_eval {|builtins.split "(a|ab)(b*)" "abbx"|};
  [%expect {| [ "" [ "a" "bb" ] "x" ] |}];
  test_parse_and_eval {|builtins.split "(ab|a)(b*)" "abbx"|};
  [%expect {| [ "" [ "ab" "b" ] "x" ] |}];
  test_parse_and_eval {|builtins.split "(a|ab)*" "ababx"|};
  [%expect {| [ "" [ "ab" ] "" [ null ] "x" [ null ] "" ] |}];
  (* Anchors are at the start and end of the whole string *)
  test_parse_and_eval {|builtins.split "^a" "aa"|};
  [%expect {| [ "" [ ] "a" ] |}];
  test_parse_and_eval {|builtins.split "a$" "aa"|};
  [%expect {| [ "a" [ ] "" ] |}];
  (* [.] matches newlines, and bytes rather than characters *)
  test_parse_and_eval {|builtins.split "." "a\nb"|};
  [%expect {| [ "" [ ] "" [ ] "" [ ] "" ] |}];
  test_parse_and_eval {|builtins.split "." "é"|};
  [%expect {| [ "" [ ] "" [ ] "" ] |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.split "(" "a"|});
  [%expect
    {|
    error: invalid regular expression '('
        ┌─ «string»:1:1
      1 │  builtins.split "(" "a"
        │  ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: invalid regular expression '('")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.split "\\d" "1"|});
  [%expect
    {|
    error: invalid regular expression '\d'
        ┌─ «string»:1:1
      1 │  builtins.split "\\d" "1"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: invalid regular expression '\\d'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.split "a" ./.|});
  [%expect
    {|
    error: expected a string but found a path
        ┌─ «string»:1:1
      1 │  builtins.split "a" ./.
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: /eval/directory
    (Nox.Diagnostic.Error "1:1: expected a string but found a path")
    |}]
;;

let%expect_test "baseNameOf" =
  test_parse_and_eval {|baseNameOf "/a/b/c"|};
  [%expect {| "c" |}];
  test_parse_and_eval {|baseNameOf "a"|};
  [%expect {| "a" |}];
  test_parse_and_eval {|builtins.baseNameOf "a/b"|};
  [%expect {| "b" |}];
  test_parse_and_eval {|baseNameOf ""|};
  [%expect {| "" |}];
  (* One trailing slash is removed, but no more *)
  test_parse_and_eval {|baseNameOf "/a/b/c/"|};
  [%expect {| "c" |}];
  test_parse_and_eval {|baseNameOf "/"|};
  [%expect {| "" |}];
  test_parse_and_eval {|baseNameOf "//"|};
  [%expect {| "" |}];
  test_parse_and_eval {|baseNameOf "a//"|};
  [%expect {| "" |}];
  (* Paths aren't imported into the store, so they don't have to exist *)
  test_parse_and_eval {|baseNameOf ./foo/bar|};
  [%expect {| "bar" |}];
  test_parse_and_eval {|baseNameOf /.|};
  [%expect {| "" |}];
  (* Attrsets are coerced *)
  test_parse_and_eval {|baseNameOf { outPath = "/x/y"; }|};
  [%expect {| "y" |}];
  test_parse_and_eval {|baseNameOf { __toString = s: "/p/q"; }|};
  [%expect {| "q" |}];
  (* Other types aren't *)
  require_does_raise (fun () -> test_parse_and_eval "baseNameOf 1");
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:1
      1 │  baseNameOf 1
        │  ^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|baseNameOf [ "a" ]|});
  [%expect
    {|
    error: cannot coerce a list to a string
        ┌─ «string»:1:1
      1 │  baseNameOf [ "a" ]
        │  ^^^^^^^^^^^^^^^^^^
        = value: [ «thunk» ]
    (Nox.Diagnostic.Error "1:1: cannot coerce a list to a string")
    |}]
;;

let%expect_test "builtins.catAttrs" =
  test_parse_and_eval {|builtins.catAttrs "a" [ { a = 1; } { b = 2; } { a = 3; } ]|};
  [%expect {| [ 1 3 ] |}];
  test_parse_and_eval {|builtins.catAttrs "a" [ ]|};
  [%expect {| [ ] |}];
  test_parse_and_eval {|builtins.catAttrs "${"a"}" [ { a = 1; } ]|};
  [%expect {| [ 1 ] |}];
  (* Values aren't forced *)
  test_parse_and_eval {|builtins.length (builtins.catAttrs "a" [ { a = throw "x"; } ])|};
  [%expect {| 1 |}];
  (* The values are the same objects as in the attrsets *)
  test_parse_and_eval
    {|let s = { a = x: x; }; in builtins.catAttrs "a" [ s ] == builtins.attrValues s|};
  [%expect {| true |}];
  (* Every element has to be an attrset *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.catAttrs "a" [ { a = 1; } 2 ]|});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.catAttrs "a" [ { a = 1; } 2 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 2
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.catAttrs 1 [ ]|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.catAttrs 1 [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.catAttrs "a" { }|});
  [%expect
    {|
    error: expected a list but found a set
        ┌─ «string»:1:1
      1 │  builtins.catAttrs "a" { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:1: expected a list but found a set")
    |}]
;;

let%expect_test "builtins.genericClosure" =
  test_parse_and_eval
    {|builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: if x.key < 5 then [ { key = x.key + 1; } ] else [ ]; }|};
  [%expect {| [ { key = 1; } { key = 2; } { key = 3; } { key = 4; } { key = 5; } ] |}];
  (* An empty start set is returned without looking at [operator] *)
  test_parse_and_eval
    {|builtins.genericClosure { startSet = [ ]; operator = throw "unused"; }|};
  [%expect {| [ ] |}];
  (* The first element with a key is kept *)
  test_parse_and_eval
    {|builtins.genericClosure { startSet = [ { key = 1; } { key = 1; v = "dup"; } ]; operator = x: [ ]; }|};
  [%expect {| [ { key = 1; } ] |}];
  (* Elements are in the order they were found: the start set, then what [operator]
     returns for each new element, in order *)
  test_parse_and_eval
    {|map (x: x.key) (builtins.genericClosure { startSet = [ { key = "a"; } { key = "b"; } ]; operator = x: if x.key == "a" then [ { key = "c"; } { key = "b"; } ] else if x.key == "b" then [ { key = "d"; } ] else [ ]; })|};
  [%expect {| [ "a" "b" "c" "d" ] |}];
  (* Keys are the same if neither is less than the other *)
  test_parse_and_eval
    {|builtins.genericClosure { startSet = [ { key = 1; } { key = 1.0; } ]; operator = x: [ ]; }|};
  [%expect {| [ { key = 1; } ] |}];
  test_parse_and_eval
    {|map (x: x.key) (builtins.genericClosure { startSet = map (k: { key = k; }) [ [ 2 ] [ 1 2 ] [ 1 ] [ 2 ] ]; operator = x: [ ]; })|};
  [%expect {| [ [ 2 ] [ 1 2 ] [ 1 ] ] |}];
  (* Only keys are forced, and only as much as comparing them needs *)
  test_parse_and_eval
    {|builtins.length (builtins.genericClosure { startSet = [ { key = 1; v = throw "x"; } ]; operator = x: [ ]; })|};
  [%expect {| 1 |}];
  test_parse_and_eval
    {|builtins.length (builtins.genericClosure { startSet = [ { key = [ 1 (throw "a") ]; } { key = [ 2 (throw "b") ]; } ]; operator = x: [ ]; })|};
  [%expect {| 2 |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.genericClosure { startSet = [ { key = 1; } { key = "a"; } ]; operator = x: [ ]; }|});
  [%expect
    {|
    error: cannot compare a string with an integer
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { startSet = [ { key = 1; } { key = "a"; } ]; operator = x: [ ]; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = values: "a" and 1
    (Nox.Diagnostic.Error "1:1: cannot compare a string with an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.genericClosure { startSet = [ { k = 1; } ]; operator = x: [ ]; }|});
  [%expect
    {|
    error: attribute 'key' missing
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { startSet = [ { k = 1; } ]; operator = x: [ ]; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: attribute 'key' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.genericClosure { startSet = [ 1 ]; operator = x: [ ]; }|});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { startSet = [ 1 ]; operator = x: [ ]; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.genericClosure { startSet = [ { key = 1; } ]; operator = 1; }|});
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { startSet = [ { key = 1; } ]; operator = 1; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: 1; }|});
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: 1; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.genericClosure { operator = x: [ ]; }|});
  [%expect
    {|
    error: attribute 'startSet' missing
        ┌─ «string»:1:1
      1 │  builtins.genericClosure { operator = x: [ ]; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: attribute 'startSet' missing")
    |}]
;;

let%expect_test "builtins.match" =
  test_parse_and_eval {|builtins.match "a(b)c" "abc"|};
  [%expect {| [ "b" ] |}];
  test_parse_and_eval {|builtins.match "abc" "abc"|};
  [%expect {| [ ] |}];
  (* The whole string has to match *)
  test_parse_and_eval {|builtins.match "ab" "abc"|};
  [%expect {| null |}];
  test_parse_and_eval {|builtins.match "b" "abc"|};
  [%expect {| null |}];
  test_parse_and_eval {|builtins.match ".*" ""|};
  [%expect {| [ ] |}];
  test_parse_and_eval {|builtins.match "  *([^ ]+) *" "  foo  "|};
  [%expect {| [ "foo" ] |}];
  (* Groups that don't participate in the match are null *)
  test_parse_and_eval {|builtins.match "(a)|(b)" "b"|};
  [%expect {| [ null "b" ] |}];
  (* Groups are the first way of matching, in backtracking order *)
  test_parse_and_eval {|builtins.match "(a|ab)(b+)" "abb"|};
  [%expect {| [ "a" "bb" ] |}];
  test_parse_and_eval {|builtins.match "(a*)*" "aa"|};
  [%expect {| [ "" ] |}];
  test_parse_and_eval {|builtins.match "[[:alpha:]]+([0-9]+)" "abc123"|};
  [%expect {| [ "123" ] |}];
  (* [.] matches newlines *)
  test_parse_and_eval {|builtins.match "a.b" "a
b"|};
  [%expect {| [ ] |}];
  test_parse_and_eval {|map (builtins.match "a(.)") [ "ab" "ac" "b" ]|};
  [%expect {| [ [ "b" ] [ "c" ] null ] |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.match "(" "a"|});
  [%expect
    {|
    error: invalid regular expression '('
        ┌─ «string»:1:1
      1 │  builtins.match "(" "a"
        │  ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: invalid regular expression '('")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.match 1 "a"|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.match 1 "a"
        │  ^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.match "a" ./.|});
  [%expect
    {|
    error: expected a string but found a path
        ┌─ «string»:1:1
      1 │  builtins.match "a" ./.
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: /eval/directory
    (Nox.Diagnostic.Error "1:1: expected a string but found a path")
    |}]
;;

let%expect_test "builtins.replaceStrings" =
  test_parse_and_eval {|builtins.replaceStrings [ "oo" "a" ] [ "a" "i" ] "foobar"|};
  [%expect {| "fabir" |}];
  (* The first string in [from] that matches is used, not the longest *)
  test_parse_and_eval {|builtins.replaceStrings [ "a" "ab" ] [ "1" "2" ] "abc"|};
  [%expect {| "1bc" |}];
  test_parse_and_eval {|builtins.replaceStrings [ "ab" "a" ] [ "1" "2" ] "abc"|};
  [%expect {| "1c" |}];
  (* Replacements aren't searched again *)
  test_parse_and_eval {|builtins.replaceStrings [ "a" "b" ] [ "b" "a" ] "ab"|};
  [%expect {| "ba" |}];
  test_parse_and_eval {|builtins.replaceStrings [ "aa" ] [ "b" ] "aaa"|};
  [%expect {| "ba" |}];
  (* An empty string matches at every position, including the end *)
  test_parse_and_eval {|builtins.replaceStrings [ "" ] [ "X" ] "abc"|};
  [%expect {| "XaXbXcX" |}];
  test_parse_and_eval {|builtins.replaceStrings [ "" ] [ "X" ] ""|};
  [%expect {| "X" |}];
  test_parse_and_eval {|builtins.replaceStrings [ "a" "" ] [ "1" "X" ] "abc"|};
  [%expect {| "1XbXcX" |}];
  test_parse_and_eval {|builtins.replaceStrings [ ] [ ] "abc"|};
  [%expect {| "abc" |}];
  (* Replacements are only forced if they're used *)
  test_parse_and_eval {|builtins.replaceStrings [ "x" ] [ (throw "unused") ] "abc"|};
  [%expect {| "abc" |}];
  test_parse_and_eval {|builtins.replaceStrings [ "x" "x" ] [ "1" (throw "unused") ] "x"|};
  [%expect {| "1" |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.replaceStrings [ "a" ] [ (throw "used") ] "abc"|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:36
      1 │  builtins.replaceStrings [ "a" ] [ (throw "used") ] "abc"
        │                                     ^^^^^^^^^^^^
        = used
    (Nox.Diagnostic.Error "1:36: an error was thrown with the following message")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.replaceStrings [ "a" ] [ ] "abc"|});
  [%expect
    {|
    error: 'from' and 'to' arguments passed to builtins.replaceStrings have different lengths
        ┌─ «string»:1:1
      1 │  builtins.replaceStrings [ "a" ] [ ] "abc"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: 'from' and 'to' arguments passed to builtins.replaceStrings have different lengths")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.replaceStrings [ "a" ] [ "b" ] ./.|});
  [%expect
    {|
    error: expected a string but found a path
        ┌─ «string»:1:1
      1 │  builtins.replaceStrings [ "a" ] [ "b" ] ./.
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: /eval/directory
    (Nox.Diagnostic.Error "1:1: expected a string but found a path")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|replaceStrings [ ] [ ] ""|});
  [%expect
    {|
    error: undefined variable 'replaceStrings'
        ┌─ «string»:1:1
      1 │  replaceStrings [ ] [ ] ""
        │  ^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'replaceStrings'")
    |}]
;;

let%expect_test "builtins.stringLength" =
  test_parse_and_eval {|builtins.stringLength ""|};
  [%expect {| 0 |}];
  test_parse_and_eval {|builtins.stringLength "abc"|};
  [%expect {| 3 |}];
  (* The length is in bytes *)
  test_parse_and_eval {|builtins.stringLength "é"|};
  [%expect {| 2 |}];
  (* The argument is coerced as in string interpolation *)
  test_parse_and_eval {|builtins.stringLength { __toString = self: "abcd"; }|};
  [%expect {| 4 |}];
  test_parse_and_eval {|builtins.stringLength { outPath = "ab"; }|};
  [%expect {| 2 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.stringLength 12");
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:1
      1 │  builtins.stringLength 12
        │  ^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 12
    (Nox.Diagnostic.Error "1:1: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|stringLength "a"|});
  [%expect
    {|
    error: undefined variable 'stringLength'
        ┌─ «string»:1:1
      1 │  stringLength "a"
        │  ^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'stringLength'")
    |}]
;;

let%expect_test "builtins.elemAt" =
  test_parse_and_eval "builtins.elemAt [ 1 2 3 ] 0";
  [%expect {| 1 |}];
  test_parse_and_eval "builtins.elemAt [ 1 2 3 ] 2";
  [%expect {| 3 |}];
  (* Other elements aren't forced *)
  test_parse_and_eval {|builtins.elemAt [ (throw "a") 2 ] 1|};
  [%expect {| 2 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.elemAt [ 1 2 3 ] 3");
  [%expect
    {|
    error: 'builtins.elemAt' called with index 3 on a list of size 3
        ┌─ «string»:1:1
      1 │  builtins.elemAt [ 1 2 3 ] 3
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: 'builtins.elemAt' called with index 3 on a list of size 3")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.elemAt [ 1 2 3 ] (-1)");
  [%expect
    {|
    error: 'builtins.elemAt' called with index -1 on a list of size 3
        ┌─ «string»:1:1
      1 │  builtins.elemAt [ 1 2 3 ] (-1)
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: 'builtins.elemAt' called with index -1 on a list of size 3")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.elemAt [ 1 ] "0"|});
  [%expect
    {|
    error: expected an integer but found a string
        ┌─ «string»:1:1
      1 │  builtins.elemAt [ 1 ] "0"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: "0"
    (Nox.Diagnostic.Error "1:1: expected an integer but found a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "elemAt [ 1 ] 0");
  [%expect
    {|
    error: undefined variable 'elemAt'
        ┌─ «string»:1:1
      1 │  elemAt [ 1 ] 0
        │  ^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'elemAt'")
    |}]
;;

let%expect_test "builtins.attrNames" =
  test_parse_and_eval "builtins.attrNames { b = 1; a = 2; }";
  [%expect {| [ "a" "b" ] |}];
  test_parse_and_eval "builtins.attrNames { }";
  [%expect {| [ ] |}];
  (* The values aren't forced *)
  test_parse_and_eval {|builtins.attrNames { a = throw "x"; }|};
  [%expect {| [ "a" ] |}];
  (* Names are sorted by bytes *)
  test_parse_and_eval
    {|builtins.attrNames { "b c" = 1; B = 2; a = 3; _ = 4; "" = 5; "é" = 6; }|};
  [%expect {| [ "" "B" "_" "a" "b c" "é" ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.attrNames [ ]");
  [%expect
    {|
    error: expected a set but found a list
        ┌─ «string»:1:1
      1 │  builtins.attrNames [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: [ ]
    (Nox.Diagnostic.Error "1:1: expected a set but found a list")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "attrNames { }");
  [%expect
    {|
    error: undefined variable 'attrNames'
        ┌─ «string»:1:1
      1 │  attrNames { }
        │  ^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'attrNames'")
    |}]
;;

let%expect_test "builtins.elem" =
  test_parse_and_eval "builtins.elem 2 [ 1 2 3 ]";
  [%expect {| true |}];
  test_parse_and_eval "builtins.elem 5 [ 1 2 3 ]";
  [%expect {| false |}];
  test_parse_and_eval "builtins.elem { a = [ 1 ]; } [ { a = [ 1 ]; } ]";
  [%expect {| true |}];
  (* Elements after a match aren't forced *)
  test_parse_and_eval {|builtins.elem 1 [ 1 (throw "a") ]|};
  [%expect {| true |}];
  test_parse_and_eval {|builtins.elem (throw "x") [ ]|};
  [%expect {| false |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.elem 1 "abc"|});
  [%expect
    {|
    error: expected a list but found a string
        ┌─ «string»:1:1
      1 │  builtins.elem 1 "abc"
        │  ^^^^^^^^^^^^^^^^^^^^^
        = value: "abc"
    (Nox.Diagnostic.Error "1:1: expected a list but found a string")
    |}]
;;

let%expect_test "builtins.tail" =
  test_parse_and_eval "builtins.tail [ 1 2 3 ]";
  [%expect {| [ 2 3 ] |}];
  test_parse_and_eval "builtins.tail [ 1 ]";
  [%expect {| [ ] |}];
  (* The first element isn't forced *)
  test_parse_and_eval {|builtins.tail [ (throw "a") 2 ]|};
  [%expect {| [ 2 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.tail [ ]");
  [%expect
    {|
    error: 'builtins.tail' called on an empty list
        ┌─ «string»:1:1
      1 │  builtins.tail [ ]
        │  ^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: 'builtins.tail' called on an empty list")
    |}]
;;

let%expect_test "builtins.foldl'" =
  test_parse_and_eval "builtins.foldl' (a: b: a + b) 0 [ 1 2 3 ]";
  [%expect {| 6 |}];
  test_parse_and_eval "builtins.foldl' (a: b: a - b) 10 [ 1 2 ]";
  [%expect {| 7 |}];
  test_parse_and_eval "builtins.foldl' (a: b: a) 0 [ ]";
  [%expect {| 0 |}];
  (* The initial value isn't forced unless it's needed *)
  test_parse_and_eval {|builtins.foldl' (a: b: b) (throw "nul") [ 1 ]|};
  [%expect {| 1 |}];
  (* Elements aren't forced unless the function forces them *)
  test_parse_and_eval {|builtins.foldl' (a: b: a) 0 [ (throw "a") ]|};
  [%expect {| 0 |}];
  test_parse_and_eval {|builtins.foldl' (a: b: { x = b; }) 0 [ (throw "a") 1 ]|};
  [%expect {| { x = 1; } |}];
  (* Each step's result is forced *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.foldl' (a: b: b) 0 [ (throw "a") 1 ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:32
      1 │  builtins.foldl' (a: b: b) 0 [ (throw "a") 1 ]
        │                                 ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:32: an error was thrown with the following message")
    |}];
  (* So is the initial value, if the list is empty *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.foldl' (a: b: a) (throw "nul") [ ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:28
      1 │  builtins.foldl' (a: b: a) (throw "nul") [ ]
        │                             ^^^^^^^^^^^
        = nul
    (Nox.Diagnostic.Error "1:28: an error was thrown with the following message")
    |}];
  (* The function is checked even if the list is empty *)
  require_does_raise (fun () -> test_parse_and_eval "builtins.foldl' 1 0 [ ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.foldl' 1 0 [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}]
;;

let%expect_test "builtins.concatMap" =
  test_parse_and_eval "builtins.concatMap (x: [ x x ]) [ 1 2 ]";
  [%expect {| [ 1 1 2 2 ] |}];
  test_parse_and_eval "builtins.concatMap (x: [ ]) [ 1 2 ]";
  [%expect {| [ ] |}];
  (* The elements of the results aren't forced *)
  test_parse_and_eval {|builtins.length (builtins.concatMap (x: [ x ]) [ (throw "a") ])|};
  [%expect {| 1 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.concatMap (x: x) [ 1 ]");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:1
      1 │  builtins.concatMap (x: x) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a list but found an integer")
    |}];
  (* The function is checked even if the list is empty *)
  require_does_raise (fun () -> test_parse_and_eval "builtins.concatMap 1 [ ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.concatMap 1 [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}]
;;

let%expect_test "builtins.sort" =
  test_parse_and_eval "builtins.sort (a: b: a < b) [ 3 1 2 ]";
  [%expect {| [ 1 2 3 ] |}];
  test_parse_and_eval {|builtins.sort (a: b: a < b) [ "b" "a" "c" ]|};
  [%expect {| [ "a" "b" "c" ] |}];
  (* The sort is stable *)
  test_parse_and_eval
    {|builtins.sort (a: b: a.k < b.k) [ { k = 1; v = "a"; } { k = 0; v = "b"; } { k = 1; v = "c"; } { k = 0; v = "d"; } ]|};
  [%expect
    {| [ { k = 0; v = "b"; } { k = 0; v = "d"; } { k = 1; v = "a"; } { k = 1; v = "c"; } ] |}];
  (* Longer lists, to sort in parallel *)
  test_parse_and_eval
    "builtins.sort (a: b: a < b) (builtins.genList (i: i * 37 - i * 37 / 200 * 200) 200) \
     == builtins.genList (i: i) 200";
  [%expect {| true |}];
  test_parse_and_eval
    "let sorted = builtins.sort (a: b: a.k < b.k) (builtins.genList (i: { k = i - i / 3 \
     * 3; inherit i; }) 200); in map (x: x.i) sorted == builtins.concatLists [ \
     (builtins.genList (i: i * 3) 67) (builtins.genList (i: i * 3 + 1) 67) \
     (builtins.genList (i: i * 3 + 2) 66) ]";
  [%expect {| true |}];
  (* The function isn't checked if the list is empty *)
  test_parse_and_eval "builtins.sort 1 [ ]";
  [%expect {| [ ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.sort 1 [ 1 ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.sort 1 [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}];
  (* Every element is forced, even with nothing to compare it to *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.sort (a: b: a < b) [ (throw "a") ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:32
      1 │  builtins.sort (a: b: a < b) [ (throw "a") ]
        │                                 ^^^^^^^^^
        = a
    (Nox.Diagnostic.Error "1:32: an error was thrown with the following message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.sort (a: b: 1) [ 1 2 ]");
  [%expect
    {|
    error: expected a Boolean but found an integer
        ┌─ «string»:1:1
      1 │  builtins.sort (a: b: 1) [ 1 2 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a Boolean but found an integer")
    |}]
;;

let%expect_test "builtins.groupBy" =
  test_parse_and_eval
    {|builtins.groupBy (x: if x > 2 then "big" else "small") [ 1 2 3 4 ]|};
  [%expect {| { big = [ 3 4 ]; small = [ 1 2 ]; } |}];
  (* Each group is in the order of the list *)
  test_parse_and_eval
    {|builtins.groupBy (x: x.k) [ { k = "b"; v = 1; } { k = "a"; v = 2; } { k = "b"; v = 3; } ]|};
  [%expect
    {| { a = [ { k = "a"; v = 2; } ]; b = [ { k = "b"; v = 1; } { k = "b"; v = 3; } ]; } |}];
  test_parse_and_eval {|builtins.groupBy (x: "k") [ ]|};
  [%expect {| { } |}];
  (* The elements aren't forced unless the function forces them *)
  test_parse_and_eval {|builtins.attrNames (builtins.groupBy (x: "k") [ (throw "a") ])|};
  [%expect {| [ "k" ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.groupBy (x: 1) [ 1 ]");
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.groupBy (x: 1) [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.groupBy 1 [ ]");
  [%expect
    {|
    error: expected a function but found an integer
        ┌─ «string»:1:1
      1 │  builtins.groupBy 1 [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a function but found an integer")
    |}]
;;

let%expect_test "builtins.listToAttrs" =
  test_parse_and_eval
    {|builtins.listToAttrs [ { name = "a"; value = 1; } { name = "b"; value = 2; } ]|};
  [%expect {| { a = 1; b = 2; } |}];
  test_parse_and_eval {|builtins.listToAttrs [ ]|};
  [%expect {| { } |}];
  (* The first element with a name wins, and later ones don't need a value *)
  test_parse_and_eval
    {|builtins.listToAttrs [ { name = "a"; value = 1; } { name = "a"; value = 2; } ]|};
  [%expect {| { a = 1; } |}];
  test_parse_and_eval
    {|builtins.listToAttrs [ { name = "a"; value = 1; } { name = "a"; } ]|};
  [%expect {| { a = 1; } |}];
  test_parse_and_eval {|builtins.listToAttrs [ { name = "a"; value = 1; extra = 2; } ]|};
  [%expect {| { a = 1; } |}];
  (* The values aren't forced *)
  test_parse_and_eval
    {|builtins.attrNames (builtins.listToAttrs [ { name = "a"; value = throw "v"; } ])|};
  [%expect {| [ "a" ] |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.listToAttrs [ { name = "a"; } ]|});
  [%expect
    {|
    error: attribute 'value' missing
        ┌─ «string»:1:1
      1 │  builtins.listToAttrs [ { name = "a"; } ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = in a {name=...; value=...;} pair
    (Nox.Diagnostic.Error "1:1: attribute 'value' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.listToAttrs [ { value = 1; } ]|});
  [%expect
    {|
    error: attribute 'name' missing
        ┌─ «string»:1:1
      1 │  builtins.listToAttrs [ { value = 1; } ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = in a {name=...; value=...;} pair
    (Nox.Diagnostic.Error "1:1: attribute 'name' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.listToAttrs [ { name = 1; value = 1; } ]|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.listToAttrs [ { name = 1; value = 1; } ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.listToAttrs [ 1 ]|});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.listToAttrs [ 1 ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}]
;;

let%expect_test "builtins.attrValues" =
  (* In the order of their names *)
  test_parse_and_eval {|builtins.attrValues { b = 1; a = 2; "é" = 3; B = 4; }|};
  [%expect {| [ 4 2 1 3 ] |}];
  test_parse_and_eval "builtins.attrValues { }";
  [%expect {| [ ] |}];
  (* The values aren't forced *)
  test_parse_and_eval {|builtins.length (builtins.attrValues { a = throw "x"; })|};
  [%expect {| 1 |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.attrValues [ ]");
  [%expect
    {|
    error: expected a set but found a list
        ┌─ «string»:1:1
      1 │  builtins.attrValues [ ]
        │  ^^^^^^^^^^^^^^^^^^^^^^^
        = value: [ ]
    (Nox.Diagnostic.Error "1:1: expected a set but found a list")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "attrValues { }");
  [%expect
    {|
    error: undefined variable 'attrValues'
        ┌─ «string»:1:1
      1 │  attrValues { }
        │  ^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: undefined variable 'attrValues'")
    |}]
;;

let%expect_test "builtins.functionArgs" =
  test_parse_and_eval {|builtins.functionArgs (x: x)|};
  [%expect {| { } |}];
  test_parse_and_eval {|builtins.functionArgs ({ x, y }: x + y)|};
  [%expect {| { x = false; y = false; } |}];
  test_parse_and_eval {|builtins.functionArgs ({ x, y ? 7 }: x + y)|};
  [%expect {| { x = false; y = true; } |}];
  test_parse_and_eval {|builtins.functionArgs ({ x, y ? 7 }: z: x + y + z)|};
  [%expect {| { x = false; y = true; } |}];
  (* A partially applied function's arguments are the next one's *)
  test_parse_and_eval {|builtins.functionArgs ((z: { x, y ? 7 }: x + y + z) 1)|};
  [%expect {| { x = false; y = true; } |}];
  test_parse_and_eval {|builtins.functionArgs builtins.map|};
  [%expect {| { } |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.functionArgs 4|});
  [%expect
    {|
    error: 'functionArgs' requires a function
        ┌─ «string»:1:1
      1 │  builtins.functionArgs 4
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: 'functionArgs' requires a function")
    |}]
;;

let%expect_test "builtins.addErrorContext" =
  test_parse_and_eval {|builtins.addErrorContext "counting" 1|};
  [%expect {| 1 |}];
  (* The message is only evaluated if there's an error *)
  test_parse_and_eval {|builtins.addErrorContext (throw "message") 1|};
  [%expect {| 1 |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.addErrorContext "counting" (throw "oh no")|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:38
      1 │  builtins.addErrorContext "counting" (throw "oh no")
        │                                       ^^^^^^^^^^^^^
        = oh no
        = counting
    (Nox.Diagnostic.Error "1:38: an error was thrown with the following message")
    |}];
  (* The outermost context comes last *)
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.addErrorContext "outer" (builtins.addErrorContext "inner" (throw "oh no"))|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:69
      1 │  builtins.addErrorContext "outer" (builtins.addErrorContext "inner" (throw "oh no"))
        │                                                                      ^^^^^^^^^^^^^
        = oh no
        = inner
        = outer
    (Nox.Diagnostic.Error "1:69: an error was thrown with the following message")
    |}];
  (* Errors stay catchable *)
  test_parse_and_eval
    {|builtins.tryEval (builtins.addErrorContext "counting" (throw "oh no"))|};
  [%expect {| { success = false; value = false; } |}];
  (* Only forcing the value is in the context, not forcing what's inside it *)
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.addErrorContext "counting" [ (throw "oh no") ]|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:40
      1 │  builtins.addErrorContext "counting" [ (throw "oh no") ]
        │                                         ^^^^^^^^^^^^^
        = oh no
    (Nox.Diagnostic.Error "1:40: an error was thrown with the following message")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.addErrorContext 1 (throw "oh no")|});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:1
      1 │  builtins.addErrorContext 1 (throw "oh no")
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
        = while evaluating the error message passed to builtins.addErrorContext
    (Nox.Diagnostic.Error "1:1: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.addErrorContext (throw "message") (throw "oh no")|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:27
      1 │  builtins.addErrorContext (throw "message") (throw "oh no")
        │                            ^^^^^^^^^^^^^^^
        = message
        = while evaluating the error message passed to builtins.addErrorContext
    (Nox.Diagnostic.Error "1:27: an error was thrown with the following message")
    |}]
;;

let%expect_test "builtins.add" =
  test_parse_and_eval "builtins.add 1 2";
  [%expect {| 3 |}];
  test_parse_and_eval "builtins.add 1 2.5";
  [%expect {| 3.5 |}];
  test_parse_and_eval "builtins.add 1.5 2";
  [%expect {| 3.5 |}];
  test_parse_and_eval "builtins.add 1.5 2.25";
  [%expect {| 3.75 |}];
  test_parse_and_eval "builtins.add (-3) 1";
  [%expect {| -2 |}];
  (* Partially applied *)
  test_parse_and_eval "map (builtins.add 10) [ 1 2 3 ]";
  [%expect {| [ 11 12 13 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.add 9223372036854775807 1");
  [%expect
    {|
    error: integer overflow in adding 9223372036854775807 + 1
        ┌─ «string»:1:1
      1 │  builtins.add 9223372036854775807 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in adding 9223372036854775807 + 1")
    |}];
  (* Only numbers are added: strings aren't concatenated, as they are by [+] *)
  require_does_raise (fun () -> test_parse_and_eval {|builtins.add "a" "b"|});
  [%expect
    {|
    error: cannot add a string to a string
        ┌─ «string»:1:1
      1 │  builtins.add "a" "b"
        │  ^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot add a string to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.add 1 "b"|});
  [%expect
    {|
    error: cannot add a string to an integer
        ┌─ «string»:1:1
      1 │  builtins.add 1 "b"
        │  ^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot add a string to an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.add ./a "b"|});
  [%expect
    {|
    error: cannot add a string to a path
        ┌─ «string»:1:1
      1 │  builtins.add ./a "b"
        │  ^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot add a string to a path")
    |}]
;;

let%expect_test "builtins.div" =
  test_parse_and_eval "builtins.div 7 2";
  [%expect {| 3 |}];
  (* Integer division rounds towards zero *)
  test_parse_and_eval "builtins.div (-7) 2";
  [%expect {| -3 |}];
  test_parse_and_eval "builtins.div 7 2.0";
  [%expect {| 3.5 |}];
  test_parse_and_eval "builtins.div 7.0 2";
  [%expect {| 3.5 |}];
  test_parse_and_eval "builtins.div 1.5 0.25";
  [%expect {| 6 |}];
  (* Partially applied *)
  test_parse_and_eval "map (builtins.div 100) [ 1 2 3 ]";
  [%expect {| [ 100 50 33 ] |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.div 1 0");
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  builtins.div 1 0
        │  ^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.div 1.0 0.0");
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  builtins.div 1.0 0.0
        │  ^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval "builtins.div (-9223372036854775807 - 1) (-1)");
  [%expect
    {|
    error: integer overflow in dividing -9223372036854775808 / -1
        ┌─ «string»:1:1
      1 │  builtins.div (-9223372036854775807 - 1) (-1)
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in dividing -9223372036854775808 / -1")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.div "a" 2|});
  [%expect
    {|
    error: cannot divide a string by an integer
        ┌─ «string»:1:1
      1 │  builtins.div "a" 2
        │  ^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot divide a string by an integer")
    |}]
;;

let%expect_test "builtins.fromTOML" =
  test_parse_and_eval {|builtins.fromTOML ""|};
  [%expect {| { } |}];
  (* It's in scope without [builtins.] *)
  test_parse_and_eval {|fromTOML "a = 1"|};
  [%expect {| { a = 1; } |}];
  test_parse_and_eval
    {|fromTOML ''
        # A comment
        int = -17
        hex = 0xdead_beef
        float = 6.626e-34
        "quoted key" = true
        string = "a\tb \u00e9"
        literal = 'a\tb'
      ''|};
  [%expect
    {| { float = 6.626e-34; hex = 3735928559; int = -17; literal = "a\\tb"; "quoted key" = true; string = "a\tb é"; } |}];
  (* Strings that span lines *)
  test_parse_and_eval
    {|fromTOML ''
        basic = """
        one \
          two"""
      ''|};
  [%expect {| { basic = "one two"; } |}];
  (* Arrays, which can span lines, and inline tables *)
  test_parse_and_eval
    {|fromTOML ''
        array = [ 1, "two", [ 3.0 ],
          { four = 4 }, # A comment
        ]
        table = { a.b = 1, c = [ ] }
      ''|};
  [%expect
    {| { array = [ 1 "two" [ 3 ] { four = 4; } ]; table = { a = { b = 1; }; c = [ ]; }; } |}];
  (* Dotted keys and tables *)
  test_parse_and_eval
    {|fromTOML ''
        a.b = 1
        a.c = 2
        [t]
        x = 1
        [t.u.v]
        y = 2
        [t.u]
        z = 3
      ''|};
  [%expect
    {| { a = { b = 1; c = 2; }; t = { u = { v = { y = 2; }; z = 3; }; x = 1; }; } |}];
  (* Arrays of tables *)
  test_parse_and_eval
    {|fromTOML ''
        [[fruit]]
        name = "apple"
        [fruit.physical]
        color = "red"
        [[fruit.variety]]
        name = "red delicious"
        [[fruit]]
        name = "banana"
      ''|};
  [%expect
    {| { fruit = [ { name = "apple"; physical = { color = "red"; }; variety = [ { name = "red delicious"; } ]; } { name = "banana"; } ]; } |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 1\na = 2"|});
  [%expect
    {|
    error: while parsing TOML: line 2: key 'a' is already defined
        ┌─ «string»:1:1
      1 │  fromTOML "a = 1\na = 2"
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 2: key 'a' is already defined")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "[t]\n[t]"|});
  [%expect
    {|
    error: while parsing TOML: line 2: table 't' is already defined
        ┌─ «string»:1:1
      1 │  fromTOML "[t]\n[t]"
        │  ^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 2: table 't' is already defined")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = { b = 1 }\na.c = 2"|});
  [%expect
    {|
    error: while parsing TOML: line 2: key 'a.c' is in something that isn't a table
        ┌─ «string»:1:1
      1 │  fromTOML "a = { b = 1 }\na.c = 2"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 2: key 'a.c' is in something that isn't a table")
    |}];
  (* A key with dots can't add to a table that a header made *)
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "[a.b]\n[a]\nb.c = 1"|});
  [%expect
    {|
    error: while parsing TOML: line 3: key 'b.c' is in a table that a header made
        ┌─ «string»:1:1
      1 │  fromTOML "[a.b]\n[a]\nb.c = 1"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 3: key 'b.c' is in a table that a header made")
    |}];
  (* But a header can add a table to one that a key with dots made *)
  test_parse_and_eval {|fromTOML "[a]\nb.c = 1\n[a.b.d]\ne = 2"|};
  [%expect {| { a = { b = { c = 1; d = { e = 2; }; }; }; } |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 01"|});
  [%expect
    {|
    error: while parsing TOML: line 1: invalid value '01'
        ┌─ «string»:1:1
      1 │  fromTOML "a = 01"
        │  ^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: while parsing TOML: line 1: invalid value '01'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|fromTOML "a = 9223372036854775808"|});
  [%expect
    {|
    error: while parsing TOML: line 1: integer '9223372036854775808' is out of range
        ┌─ «string»:1:1
      1 │  fromTOML "a = 9223372036854775808"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 1: integer '9223372036854775808' is out of range")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 1e400"|});
  [%expect
    {|
    error: while parsing TOML: line 1: float '1e400' is out of range
        ┌─ «string»:1:1
      1 │  fromTOML "a = 1e400"
        │  ^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 1: float '1e400' is out of range")
    |}];
  (* Numbers in each base, with underscores, and floats *)
  test_parse_and_eval
    {|fromTOML "a = 0xdead_BEEF\nb = 0o755\nc = 0b1101\nd = 1_000\ne = -1_0.2_5e1\nf = -inf"|};
  [%expect {| { a = 3735928559; b = 493; c = 13; d = 1000; e = -102.5; f = -inf; } |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 1__0"|});
  [%expect
    {|
    error: while parsing TOML: line 1: underscores in '1__0' have to be between digits
        ┌─ «string»:1:1
      1 │  fromTOML "a = 1__0"
        │  ^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 1: underscores in '1__0' have to be between digits")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 0x8000000000000000"|});
  [%expect
    {|
    error: while parsing TOML: line 1: integer '0x8000000000000000' is out of range
        ┌─ «string»:1:1
      1 │  fromTOML "a = 0x8000000000000000"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 1: integer '0x8000000000000000' is out of range")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = \"x"|});
  [%expect
    {|
    error: while parsing TOML: line 1: unterminated string
        ┌─ «string»:1:1
      1 │  fromTOML "a = \"x"
        │  ^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: while parsing TOML: line 1: unterminated string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 1 b = 2"|});
  [%expect
    {|
    error: while parsing TOML: line 1: expected the end of the line but found 'b'
        ┌─ «string»:1:1
      1 │  fromTOML "a = 1 b = 2"
        │  ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: line 1: expected the end of the line but found 'b'")
    |}];
  (* Dates and times aren't supported *)
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = 1979-05-27"|});
  [%expect
    {|
    error: while parsing TOML: Dates and times are not supported
        ┌─ «string»:1:1
      1 │  fromTOML "a = 1979-05-27"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: Dates and times are not supported")
    |}];
  (* Nix strings can't contain NUL *)
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML "a = \"\\u0000\""|});
  [%expect
    {|
    error: while parsing TOML: input string '␀' cannot be represented as Nix string because it contains null bytes
        ┌─ «string»:1:1
      1 │  fromTOML "a = \"\\u0000\""
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: while parsing TOML: input string '\226\144\128' cannot be represented as Nix string because it contains null bytes")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|fromTOML 1|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  fromTOML 1
        │  ^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}]
;;

let%expect_test "builtins.getAttr" =
  test_parse_and_eval {|builtins.getAttr "a" { a = 1; b = 2; }|};
  [%expect {| 1 |}];
  (* Other attributes' values aren't evaluated *)
  test_parse_and_eval {|builtins.getAttr "a" { a = 1; b = throw "oh no"; }|};
  [%expect {| 1 |}];
  test_parse_and_eval {|builtins.getAttr "${"a"}" { a = 1; }|};
  [%expect {| 1 |}];
  test_parse_and_eval {|builtins.getAttr "or" { or = 1; }|};
  [%expect {| 1 |}];
  (* A name that can't be written without quotes *)
  test_parse_and_eval {|builtins.getAttr "a b" { "a b" = 1; }|};
  [%expect {| 1 |}];
  (* Partially applied *)
  test_parse_and_eval {|map (builtins.getAttr "a") [ { a = 1; } { a = 2; } ]|};
  [%expect {| [ 1 2 ] |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.getAttr "b" { a = 1; }|});
  [%expect
    {|
    error: attribute 'b' missing
        ┌─ «string»:1:1
      1 │  builtins.getAttr "b" { a = 1; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: attribute 'b' missing")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.getAttr 1 { }|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.getAttr 1 { }
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.getAttr "a" 1|});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.getAttr "a" 1
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}]
;;

let%expect_test "builtins.hasAttr" =
  test_parse_and_eval {|builtins.hasAttr "a" { a = 1; }|};
  [%expect {| true |}];
  test_parse_and_eval {|builtins.hasAttr "b" { a = 1; }|};
  [%expect {| false |}];
  (* The attribute's value isn't evaluated *)
  test_parse_and_eval {|builtins.hasAttr "a" { a = throw "oh no"; }|};
  [%expect {| true |}];
  test_parse_and_eval {|builtins.hasAttr "${"a"}" { a = 1; }|};
  [%expect {| true |}];
  test_parse_and_eval {|builtins.hasAttr "or" { or = 1; }|};
  [%expect {| true |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.hasAttr 1 { }|});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:1
      1 │  builtins.hasAttr 1 { }
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.hasAttr "a" 1|});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  builtins.hasAttr "a" 1
        │  ^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}]
;;

let%expect_test "builtins.intersectAttrs" =
  (* The first is smaller *)
  test_parse_and_eval
    {| builtins.intersectAttrs { b = abort "b"; d = abort "d"; } { a = 1; b = 2; c = 3; } |};
  [%expect {| { b = 2; } |}];
  (* The second is smaller *)
  test_parse_and_eval
    {| builtins.intersectAttrs { a = abort "a"; b = abort "b"; c = abort "c"; } { b = 2; d = 4; } |};
  [%expect {| { b = 2; } |}];
  test_parse_and_eval {| builtins.intersectAttrs { } { a = 1; } |};
  [%expect {| { } |}];
  test_parse_and_eval {| builtins.intersectAttrs { a = 1; } { } |};
  [%expect {| { } |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.intersectAttrs { } [ ] |});
  [%expect
    {|
    error: expected a set but found a list
        ┌─ «string»:1:2
      1 │   builtins.intersectAttrs { } [ ]
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: [ ]
    (Nox.Diagnostic.Error "1:2: expected a set but found a list")
    |}]
;;

let%expect_test "builtins.dirOf" =
  (* A path gives a path, and the root is its own parent *)
  test_parse_and_eval {| [ (dirOf /a/b) (dirOf /a) (dirOf /.) ] |};
  [%expect {| [ /a / / ] |}];
  (* A string is cut at its last slash, even a trailing one *)
  test_parse_and_eval
    {| [ (dirOf "/a/b") (dirOf "a/b/") (dirOf "a//b") (dirOf "a") (dirOf "") (dirOf "/") (dirOf "//a") ] |};
  [%expect {| [ "/a" "a/b" "a/" "." "." "/" "/" ] |}];
  test_parse_and_eval
    {| [ (dirOf { outPath = "/x/y"; }) (builtins.dirOf { __toString = s: "p/q"; }) ] |};
  [%expect {| [ "/x" "p" ] |}];
  (* The context is kept *)
  test_parse_and_eval {| builtins.getContext (dirOf "${builtins.toFile "f" "x"}/sub") |};
  [%expect {| { "/nix/store/x93g3gvygaiq7h4b6zls3w7l5az1y526-f" = { path = true; }; } |}];
  require_does_raise (fun () -> test_parse_and_eval {| dirOf 1 |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:2
      1 │   dirOf 1
        │   ^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: cannot coerce an integer to a string")
    |}]
;;

let%expect_test "builtins.splitVersion" =
  test_parse_and_eval
    {| map builtins.splitVersion [ "1.2.3" "2.3a" "1.2-pre.4" "1.2.3-rc1" "10.20alpha3beta" ] |};
  [%expect
    {| [ [ "1" "2" "3" ] [ "2" "3" "a" ] [ "1" "2" "pre" "4" ] [ "1" "2" "3" "rc" "1" ] [ "10" "20" "alpha" "3" "beta" ] ] |}];
  (* Empty components are dropped, and other characters than [.] and [-] aren't separators *)
  test_parse_and_eval
    {| map builtins.splitVersion [ "" "..a.." "1..2" "1.2.3." "-1" "1_2" ] |};
  [%expect {| [ [ ] [ "a" ] [ "1" "2" ] [ "1" "2" "3" ] [ "1" ] [ "1" "_" "2" ] ] |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.splitVersion 1 |});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:2
      1 │   builtins.splitVersion 1
        │   ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: expected a string but found an integer")
    |}]
;;

let%expect_test "builtins.storeDir" =
  test_parse_and_eval {| builtins.storeDir |};
  [%expect {| "/nix/store" |}];
  test_parse_and_eval {| builtins.getContext builtins.storeDir |};
  [%expect {| { } |}]
;;

let%expect_test "builtins.typeOf" =
  test_parse_and_eval
    {| map builtins.typeOf [ 1 1.5 true "s" "${builtins.toFile "f" "x"}" /a null { } [ ] ] |};
  [%expect {| [ "int" "float" "bool" "string" "string" "path" "null" "set" "list" ] |}];
  (* Builtins, partially applied or not, are lambdas, and a set with [__functor] is a set *)
  test_parse_and_eval
    {| map builtins.typeOf [ (x: x) builtins.sub (builtins.sub 1) { __functor = s: x: x; } ] |};
  [%expect {| [ "lambda" "lambda" "lambda" "set" ] |}]
;;

let%expect_test "builtins.fromJSON" =
  test_parse_and_eval
    {| builtins.fromJSON '' { "a": [true, false, null, "x\n\u00e9\ud83d\ude00\/"], "b": {} } '' |};
  [%expect {| { a = [ true false null "x\né😀/" ]; b = { }; } |}];
  (* The last of duplicate keys wins *)
  test_parse_and_eval {| builtins.fromJSON ''{"a": 1, "b": 2, "a": 3}'' |};
  [%expect {| { a = 3; b = 2; } |}];
  test_parse_and_eval {| builtins.fromJSON ''{"__toString": 1}'' |};
  [%expect {| { __toString = 1; } |}];
  test_parse_and_eval {| builtins.fromJSON "[-0, -0.0, 1.0, 1E2, 2.5e-1, 1e-400]" |};
  [%expect {| [ 0 -0 1 100 0.25 0 ] |}];
  test_parse_and_eval
    {| builtins.fromJSON "[9223372036854775807, -9223372036854775808]" |};
  [%expect {| [ 9223372036854775807 -9223372036854775808 ] |}];
  (* Integers beyond 64 bits become floats, except positive ones that fit unsigned *)
  test_parse_and_eval
    {| builtins.fromJSON "[-9223372036854775809, 18446744073709551616]" |};
  [%expect {| [ -9.22337e+18 1.84467e+19 ] |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| builtins.fromJSON "9223372036854775808" |});
  [%expect
    {|
    error: unsigned json number 9223372036854775808 outside of Nix integer range
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "9223372036854775808"
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: unsigned json number 9223372036854775808 outside of Nix integer range")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "1e400" |});
  [%expect
    {|
    error: while decoding a JSON string: number overflow parsing '1e400'
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "1e400"
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: number overflow parsing '1e400'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| builtins.fromJSON ''{"a\u0000b": 1}'' |});
  [%expect
    {|
    error: input string 'a␀b' cannot be represented as Nix string because it contains null bytes
        ┌─ «string»:1:2
      1 │   builtins.fromJSON ''{"a\u0000b": 1}''
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: input string 'a\226\144\128b' cannot be represented as Nix string because it contains null bytes")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| builtins.fromJSON ''"a\u0000b"'' |});
  [%expect
    {|
    error: input string 'a␀b' cannot be represented as Nix string because it contains null bytes
        ┌─ «string»:1:2
      1 │   builtins.fromJSON ''"a\u0000b"''
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: input string 'a\226\144\128b' cannot be represented as Nix string because it contains null bytes")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON ''"\ud800"'' |});
  [%expect
    {|
    error: while decoding a JSON string: json > string: Failed to convert string to correct length. Invalid string of jsonaf bug
        ┌─ «string»:1:2
      1 │   builtins.fromJSON ''"\ud800"''
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: json > string: Failed to convert string to correct length. Invalid string of jsonaf bug")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "01" |});
  [%expect
    {|
    error: while decoding a JSON string: json > number: invalid number '01'
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "01"
        │   ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: json > number: invalid number '01'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "1." |});
  [%expect
    {|
    error: while decoding a JSON string: json > number: invalid number '1.'
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "1."
        │   ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: json > number: invalid number '1.'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "[1,]" |});
  [%expect
    {|
    error: while decoding a JSON string: json > array: unexpected character: ']'
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "[1,]"
        │   ^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: json > array: unexpected character: ']'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "1 2" |});
  [%expect
    {|
    error: while decoding a JSON string: : end_of_input
        ┌─ «string»:1:2
      1 │   builtins.fromJSON "1 2"
        │   ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: while decoding a JSON string: : end_of_input")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.fromJSON "" |});
  [%expect
    {|
    error: while decoding a JSON string: json: not enough input
        ┌─ «string»:1:2
      1 │   builtins.fromJSON ""
        │   ^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: while decoding a JSON string: json: not enough input")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| builtins.fromJSON (builtins.appendContext "1" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; }) |});
  [%expect
    {|
    error: the string '1' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:1:2
      1 │   builtins.fromJSON (builtins.appendContext "1" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; })
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: the string '1' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}]
;;

(* [s] refers to a store path, and [t] to a derivation's outputs *)
let with_contexts expr =
  test_parse_and_eval
    ({|let
         b = builtins;
         s = b.appendContext "s" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; };
         t = b.appendContext "t" { "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { outputs = [ "out" "dev" ]; allOutputs = true; }; };
       in |}
     ^ expr)
;;

let%expect_test "builtins.appendContext and builtins.getContext" =
  with_contexts "b.getContext s";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  with_contexts "b.getContext t";
  [%expect
    {| { "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  test_parse_and_eval {|builtins.getContext "plain"|};
  [%expect {| { } |}];
  (* Contexts are merged *)
  with_contexts
    {|b.getContext (b.appendContext t { "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { path = true; outputs = [ "lib" ]; }; })|};
  [%expect
    {| { "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "lib" "out" ]; path = true; }; } |}];
  (* Store paths are canonicalized *)
  test_parse_and_eval
    {|builtins.getContext (builtins.appendContext "" { "/nix//store/./aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/" = { path = true; }; })|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  (* Paths with different kinds of elements, interleaved *)
  test_parse_and_eval
    {|builtins.getContext (builtins.appendContext "" {
        "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a.drv" = { allOutputs = true; };
        "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-b" = { path = true; };
        "/nix/store/cccccccccccccccccccccccccccccccc-c.drv" = { outputs = [ "out" ]; };
        "/nix/store/dddddddddddddddddddddddddddddddd-d.drv" = { path = true; outputs = [ "out" "dev" ]; };
      })|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a.drv" = { allOutputs = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-b" = { path = true; }; "/nix/store/cccccccccccccccccccccccccccccccc-c.drv" = { outputs = [ "out" ]; }; "/nix/store/dddddddddddddddddddddddddddddddd-d.drv" = { outputs = [ "dev" "out" ]; path = true; }; } |}];
  (* Nothing is added for a path with none of [path], [allOutputs] or [outputs] *)
  test_parse_and_eval
    {|builtins.hasContext (builtins.appendContext "" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = false; }; })|};
  [%expect {| false |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.appendContext "" { "/tmp/foo" = { path = true; }; }|});
  [%expect
    {|
    error: context key '/tmp/foo' is not a store path
        ┌─ «string»:1:1
      1 │  builtins.appendContext "" { "/tmp/foo" = { path = true; }; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: context key '/tmp/foo' is not a store path")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.appendContext "" { "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-foo" = { path = true; }; }|});
  [%expect
    {|
    error: context key '/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-foo' is not a store path
        ┌─ «string»:1:1
      1 │  builtins.appendContext "" { "/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-foo" = { path = true; }; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: context key '/nix/store/eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee-foo' is not a store path")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.appendContext "" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { outputs = [ "out" ]; }; }|});
  [%expect
    {|
    error: tried to add derivation output context of /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo, which is not a derivation, to a string
        ┌─ «string»:1:1
      1 │  builtins.appendContext "" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { outputs = [ "out" ]; }; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: tried to add derivation output context of /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo, which is not a derivation, to a string")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.appendContext "" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { allOutputs = true; }; }|});
  [%expect
    {|
    error: tried to add all-outputs context of /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo, which is not a derivation, to a string
        ┌─ «string»:1:1
      1 │  builtins.appendContext "" { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { allOutputs = true; }; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: tried to add all-outputs context of /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo, which is not a derivation, to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.getContext ./foo");
  [%expect
    {|
    error: expected a string but found a path
        ┌─ «string»:1:1
      1 │  builtins.getContext ./foo
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: /eval/directory/foo
    (Nox.Diagnostic.Error "1:1: expected a string but found a path")
    |}]
;;

let%expect_test "builtins.hasContext and builtins.unsafeDiscardStringContext" =
  with_contexts "[ (b.hasContext s) (b.hasContext \"s\") ]";
  [%expect {| [ true false ] |}];
  with_contexts "b.getContext (b.unsafeDiscardStringContext s)";
  [%expect {| { } |}];
  with_contexts "b.unsafeDiscardStringContext s";
  [%expect {| "s" |}]
;;

let%expect_test "string operations keep context" =
  with_contexts "b.getContext (s + t)";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  with_contexts {|b.getContext "${s}-${t}"|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  with_contexts "b.getContext (b.toString [ s t ])";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  with_contexts "b.getContext (b.toString { outPath = s; })";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  (* The separator's context too *)
  with_contexts {|b.getContext (b.concatStringsSep t [ s "q" ])|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  (* Only replacements that are used *)
  with_contexts {|b.getContext (b.replaceStrings [ "s" "z" ] [ t "unused" ] s)|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar.drv" = { allOutputs = true; outputs = [ "dev" "out" ]; }; } |}];
  with_contexts {|b.getContext (b.replaceStrings [ "z" ] [ t ] s)|};
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  (* Even if the result is empty *)
  with_contexts "b.getContext (b.substring 5 1 s)";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  with_contexts "b.getContext (b.baseNameOf s)";
  [%expect
    {| { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; } |}];
  (* But not the strings that [match] and [split] return *)
  with_contexts {|b.getContext (b.head (b.split "s" ("a" + s + "b")))|};
  [%expect {| { } |}];
  with_contexts {|b.getContext (b.head (b.match "(.*)" s))|};
  [%expect {| { } |}]
;;

let%expect_test "context is ignored when comparing strings" =
  with_contexts {|[ (s == "s") (s < "t") (b.elem s [ "s" ]) (b.stringLength t) ]|};
  [%expect {| [ true true true 1 ] |}]
;;

let%expect_test "strings that can't have context" =
  require_does_raise (fun () -> with_contexts "{ ${s} = 1; }");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:15
      5 │         in { ${s} = 1; }
        │                ^
    (Nox.Diagnostic.Error
     "5:15: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "{ s = 1; }.${s}");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:22
      5 │         in { s = 1; }.${s}
        │                       ^^^^
    (Nox.Diagnostic.Error
     "5:22: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.hasAttr s { }");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.hasAttr s { }
        │            ^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.getAttr s { }");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.getAttr s { }
        │            ^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.parseDrvName s");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.parseDrvName s
        │            ^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.getEnv s");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.getEnv s
        │            ^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.removeAttrs { } [ s ]");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.removeAttrs { } [ s ]
        │            ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.catAttrs s [ ]");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.catAttrs s [ ]
        │            ^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () ->
    with_contexts "b.listToAttrs [ { name = s; value = 1; } ]");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.listToAttrs [ { name = s; value = 1; } ]
        │            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "b.groupBy (x: s) [ 1 ]");
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.groupBy (x: s) [ 1 ]
        │            ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts {|b.compareVersions s "1"|});
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.compareVersions s "1"
        │            ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts {|b.match s "s"|});
  [%expect
    {|
    error: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')
        ┌─ «string»:5:11
      5 │         in b.match s "s"
        │            ^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: the string 's' is not allowed to refer to a store path (such as '/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo')")
    |}];
  require_does_raise (fun () -> with_contexts "./a/${s}");
  [%expect
    {|
    error: a string that refers to a store path cannot be appended to a path
        ┌─ «string»:5:11
      5 │         in ./a/${s}
        │            ^^^^^^^^
    (Nox.Diagnostic.Error
     "5:11: a string that refers to a store path cannot be appended to a path")
    |}]
;;

let%expect_test "builtins.hashString" =
  test_parse_and_eval {|builtins.hashString "md5" "abc"|};
  [%expect {| "900150983cd24fb0d6963f7d28e17f72" |}];
  test_parse_and_eval {|builtins.hashString "sha1" ""|};
  [%expect {| "da39a3ee5e6b4b0d3255bfef95601890afd80709" |}];
  test_parse_and_eval {|builtins.hashString "sha256" "abc"|};
  [%expect {| "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" |}];
  test_parse_and_eval {|builtins.hashString "sha512" ""|};
  [%expect
    {| "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e" |}];
  (* The string's context is ignored *)
  test_parse_and_eval {|builtins.hashString "sha256" (builtins.toFile "a" "b")|};
  [%expect {| "8624a8855b29995f1b3ede86c0e41cef12585d4ec5ee5423a3e09f11cac82109" |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.hashString "sha3" "x"|});
  [%expect
    {|
    error: unknown hash algorithm 'sha3', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'
        ┌─ «string»:1:1
      1 │  builtins.hashString "sha3" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: unknown hash algorithm 'sha3', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.hashString (builtins.appendContext "sha256" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a" = { path = true; }; }) "x"|});
  [%expect
    {|
    error: the string 'sha256' is not allowed to refer to a store path (such as '/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a')
        ┌─ «string»:1:1
      1 │  builtins.hashString (builtins.appendContext "sha256" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a" = { path = true; }; }) "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: the string 'sha256' is not allowed to refer to a store path (such as '/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a')")
    |}]
;;

let%expect_test "builtins.convertHash" =
  test_parse_and_eval
    {|builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; toHashFormat = "base16"; }|};
  [%expect {| "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"; hashAlgo = "sha256"; toHashFormat = "nix32"; }|};
  [%expect {| "1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "sha256:1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s"; toHashFormat = "base64"; }|};
  [%expect {| "ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0=" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "md5:900150983cd24fb0d6963f7d28e17f72"; toHashFormat = "sri"; }|};
  [%expect {| "md5-kAFQmDzST7DWlj99KOF/cg==" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "kAFQmDzST7DWlj99KOF/cg=="; hashAlgo = "md5"; toHashFormat = "nix32"; }|};
  [%expect {| "3jgzhjhz9zjvbb0kyj7jc500ch" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "sha512-z4PhNX7vuL3xVChQ1m2AB9Yg5AULVxXcg/SpIdNs6c5H0NE8XYXysP+DGNKHfuwvY7kxvUdBeoGlODJ6+SfaPg=="; toHashFormat = "base16"; }|};
  [%expect
    {| "cf83e1357eefb8bdf1542850d66d8007d620e4050b5715dc83f4a921d36ce9ce47d0d13c5d85f2b0ff8318d2877eec2f63b931bd47417a81a538327af927da3e" |}];
  test_parse_and_eval
    {|builtins.convertHash { hash = "sha1:da39a3ee5e6b4b0d3255bfef95601890afd80709"; toHashFormat = "sri"; }|};
  [%expect {| "sha1-2jmj7l5rSw0yVb/vlWAYkK/YBwk=" |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.convertHash { hash = "abc"; toHashFormat = "nix32"; }|});
  [%expect
    {|
    error: hash 'abc' does not include a type, nor is the type otherwise known from context
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "abc"; toHashFormat = "nix32"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: hash 'abc' does not include a type, nor is the type otherwise known from context")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; toHashFormat = "nope"; }|});
  [%expect
    {|
    error: unknown hash format 'nope', expect 'base16', 'base32', 'base64', or 'sri'
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; toHashFormat = "nope"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: unknown hash format 'nope', expect 'base16', 'base32', 'base64', or 'sri'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; hashAlgo = "sha1"; toHashFormat = "sri"; }|});
  [%expect
    {|
    error: hash 'sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0=' should have type 'sha1'
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; hashAlgo = "sha1"; toHashFormat = "sri"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: hash 'sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0=' should have type 'sha1'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.convertHash { hash = "sha1:zzzz"; toHashFormat = "sri"; }|});
  [%expect
    {|
    error: hash 'zzzz' has wrong length for hash algorithm 'sha1'
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "sha1:zzzz"; toHashFormat = "sri"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: hash 'zzzz' has wrong length for hash algorithm 'sha1'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.convertHash { hash = "foo:abc"; toHashFormat = "sri"; }|});
  [%expect
    {|
    error: unknown hash algorithm 'foo', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "foo:abc"; toHashFormat = "sri"; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: unknown hash algorithm 'foo', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.convertHash { }|});
  [%expect
    {|
    error: attribute 'hash' missing
        ┌─ «string»:1:1
      1 │  builtins.convertHash { }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: attribute 'hash' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; }|});
  [%expect
    {|
    error: attribute 'toHashFormat' missing
        ┌─ «string»:1:1
      1 │  builtins.convertHash { hash = "sha256-ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="; }
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: attribute 'toHashFormat' missing")
    |}]
;;

let%expect_test "builtins.toFile" =
  test_parse_and_eval {|builtins.toFile "foo" "bar"|};
  [%expect {| "/nix/store/vxjiwkjkn7x4079qvh1jkl5pn05j2aw0-foo" |}];
  test_parse_and_eval {|builtins.getContext (builtins.toFile "x" "y")|};
  [%expect {| { "/nix/store/lfngsssysp6h1v4ccqg23c52s9sjl779-x" = { path = true; }; } |}];
  test_parse_and_eval {|builtins.toFile ".a" "x"|};
  [%expect {| "/nix/store/asd5znqvqny47n2kaa06zr46k6b2hx9h-.a" |}];
  (* Store paths in the contents are references, which change the path *)
  test_parse_and_eval
    {|builtins.toFile "x" (builtins.appendContext "" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a" = { path = true; }; })|};
  [%expect {| "/nix/store/k67h4sya3pll7qgcywrz3j8xbla5xr4h-x" |}];
  test_parse_and_eval
    {|let a = builtins.toFile "a" "a"; b = builtins.toFile "b" "b"; in builtins.toFile "x" "${b} ${a} ${b}"|};
  [%expect {| "/nix/store/573k9wv894x8qsh9bakx5djlg9kvidyk-x" |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.toFile "x" (builtins.appendContext "" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a.drv" = { outputs = ["out"]; }; })|});
  [%expect
    {|
    error: files created by builtins.toFile may not reference derivations, but x references !out!0123456789abcdfghijklmnpqrsvwxyz-a.drv
        ┌─ «string»:1:1
      1 │  builtins.toFile "x" (builtins.appendContext "" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a.drv" = { outputs = ["out"]; }; })
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: files created by builtins.toFile may not reference derivations, but x references !out!0123456789abcdfghijklmnpqrsvwxyz-a.drv")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.toFile "x" (builtins.appendContext "" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a.drv" = { allOutputs = true; }; })|});
  [%expect
    {|
    error: files created by builtins.toFile may not reference derivations, but x references =0123456789abcdfghijklmnpqrsvwxyz-a.drv
        ┌─ «string»:1:1
      1 │  builtins.toFile "x" (builtins.appendContext "" { "/nix/store/0123456789abcdfghijklmnpqrsvwxyz-a.drv" = { allOutputs = true; }; })
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: files created by builtins.toFile may not reference derivations, but x references =0123456789abcdfghijklmnpqrsvwxyz-a.drv")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.toFile (builtins.toFile "a" "b") "x"|});
  [%expect
    {|
    error: the string '/nix/store/g76zcpqc540lrc8i6g7xy6ip0npn2hnp-a' is not allowed to refer to a store path (such as '/nix/store/g76zcpqc540lrc8i6g7xy6ip0npn2hnp-a')
        ┌─ «string»:1:1
      1 │  builtins.toFile (builtins.toFile "a" "b") "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: the string '/nix/store/g76zcpqc540lrc8i6g7xy6ip0npn2hnp-a' is not allowed to refer to a store path (such as '/nix/store/g76zcpqc540lrc8i6g7xy6ip0npn2hnp-a')")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile "a b" "x"|});
  [%expect
    {|
    error: path 'dm85kbl5cy82j2dzvy1874s14y3salv3-a b' is not a valid store path: name 'a b' contains illegal character ' '
        ┌─ «string»:1:1
      1 │  builtins.toFile "a b" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path 'dm85kbl5cy82j2dzvy1874s14y3salv3-a b' is not a valid store path: name 'a b' contains illegal character ' '")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile "a/b" "x"|});
  [%expect
    {|
    error: path '9d0sm13c3pj0msx6gd27izjkbmdnpbf2-a/b' is not a valid store path: name 'a/b' contains illegal character '/'
        ┌─ «string»:1:1
      1 │  builtins.toFile "a/b" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path '9d0sm13c3pj0msx6gd27izjkbmdnpbf2-a/b' is not a valid store path: name 'a/b' contains illegal character '/'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile "" "x"|});
  [%expect
    {|
    error: path '9r1mh2rc3s3i33vpdw86kqqyvy9i1y4w-' is not a valid store path: name must not be empty
        ┌─ «string»:1:1
      1 │  builtins.toFile "" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path '9r1mh2rc3s3i33vpdw86kqqyvy9i1y4w-' is not a valid store path: name must not be empty")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile "." "x"|});
  [%expect
    {|
    error: path '1ka9gw6ddkrf0b8k65q7p46xbgb9wdr8-.' is not a valid store path: name '.' is not valid
        ┌─ «string»:1:1
      1 │  builtins.toFile "." "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path '1ka9gw6ddkrf0b8k65q7p46xbgb9wdr8-.' is not a valid store path: name '.' is not valid")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile ".." "x"|});
  [%expect
    {|
    error: path 'hv29bhyiqgqrrvfwnrc9gg9g9cw83k4b-..' is not a valid store path: name '..' is not valid
        ┌─ «string»:1:1
      1 │  builtins.toFile ".." "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path 'hv29bhyiqgqrrvfwnrc9gg9g9cw83k4b-..' is not a valid store path: name '..' is not valid")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile ".-a" "x"|});
  [%expect
    {|
    error: path 'g7wasvn73490h0wf91fi01lavjcr2ira-.-a' is not a valid store path: name '.-a' is not valid: first dash-separated component must not be '.'
        ┌─ «string»:1:1
      1 │  builtins.toFile ".-a" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path 'g7wasvn73490h0wf91fi01lavjcr2ira-.-a' is not a valid store path: name '.-a' is not valid: first dash-separated component must not be '.'")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|builtins.toFile "..-a" "x"|});
  [%expect
    {|
    error: path 'rwf19106d4i8i8ip3adrwm5wwcs8gvbj-..-a' is not a valid store path: name '..-a' is not valid: first dash-separated component must not be '..'
        ┌─ «string»:1:1
      1 │  builtins.toFile "..-a" "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path 'rwf19106d4i8i8ip3adrwm5wwcs8gvbj-..-a' is not a valid store path: name '..-a' is not valid: first dash-separated component must not be '..'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|builtins.toFile (builtins.concatStringsSep "" (builtins.genList (_: "a") 212)) "x"|});
  [%expect
    {|
    error: path 'sk7z62nqxdj2sb8x397my8i4803lhvai-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' is not a valid store path: name 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' must be no longer than 211 characters
        ┌─ «string»:1:1
      1 │  builtins.toFile (builtins.concatStringsSep "" (builtins.genList (_: "a") 212)) "x"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: path 'sk7z62nqxdj2sb8x397my8i4803lhvai-aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' is not a valid store path: name 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa' must be no longer than 211 characters")
    |}]
;;

let%expect_test "builtins.toJSON" =
  test_parse_and_eval
    {| map builtins.toJSON [ null true false 0 (-12) 9223372036854775807 [ ] { } [ 1 [ 2 ] ] ] |};
  [%expect
    {| [ "null" "true" "false" "0" "-12" "9223372036854775807" "[]" "{}" "[1,[2]]" ] |}];
  (* Floats have the fewest digits that round-trip, and an exponent when they're very
     large or small *)
  test_parse_and_eval
    {|
    map builtins.toJSON [
      1.0 1.44 0.1 (1.0 / 3) 100.0 12345678.9 (-2.5) (-1.0 * 0.0)
      123456789012345.0 1234567890123456.0 1.0e15 3.0e15 1.0e20 1.0e100
      1.7976931348623157e308 0.0001 0.00001 1.5e-7 (1.0e308 * 10)
    ]
    |};
  [%expect
    {| [ "1.0" "1.44" "0.1" "0.3333333333333333" "100.0" "12345678.9" "-2.5" "-0.0" "123456789012345.0" "1.234567890123456e+15" "1e+15" "3e+15" "1e+20" "1e+100" "1.7976931348623157e+308" "0.0001" "1e-05" "1.5e-07" "null" ] |}];
  (* Only control characters are escaped *)
  test_parse_and_eval {| map builtins.toJSON [ "a\tb\rc\nd\"e\\f/g<>&'" "é∂😀" ] |};
  [%expect {| [ "\"a\\tb\\rc\\nd\\\"e\\\\f/g<>&'\"" "\"é∂😀\"" ] |}];
  (* Raw control characters, which Nix strings can't escape *)
  test_parse_and_eval "builtins.toJSON \"\x01\x1f\x7f\x08\x0c\"";
  [%expect {| "\"\\u0001\\u001f\\b\\f\"" |}];
  (* Keys are sorted by their bytes *)
  test_parse_and_eval
    {| builtins.toJSON { b = 1; a = 2; B = 3; _ = 4; "é" = 5; "x\ny" = { }; } |};
  [%expect {| "{\"B\":3,\"_\":4,\"a\":2,\"b\":1,\"x\\ny\":{},\"é\":5}" |}];
  test_parse_and_eval
    {|
    builtins.toJSON [
      { __toString = self: "s"; outPath = throw "unused"; }
      { outPath = { outPath = 1; }; }
      { __toString = self: /foo; }
    ]
    |};
  [%expect {| "[\"s\",1,\"/foo\"]" |}];
  test_parse_and_eval
    {| builtins.getContext (builtins.toJSON [ (builtins.toFile "a" "b") ]) |};
  [%expect {| { "/nix/store/g76zcpqc540lrc8i6g7xy6ip0npn2hnp-a" = { path = true; }; } |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.toJSON (x: x) |});
  [%expect
    {|
    error: cannot convert a function to JSON
        ┌─ «string»:1:2
      1 │   builtins.toJSON (x: x)
        │   ^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: cannot convert a function to JSON")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| builtins.toJSON [ builtins.map ] |});
  [%expect
    {|
    error: cannot convert the built-in function 'map' to JSON
        ┌─ «string»:1:2
      1 │   builtins.toJSON [ builtins.map ]
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: cannot convert the built-in function 'map' to JSON")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| builtins.toJSON { __toString = self: 1; } |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:2
      1 │   builtins.toJSON { __toString = self: 1; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: cannot coerce an integer to a string")
    |}];
  (* Invalid UTF-8: a lone continuation byte, a truncated sequence, an overlong encoding
     and a surrogate. These don't print the error's source, which would put the invalid
     UTF-8 in this file. *)
  require_does_raise (fun () ->
    Test_eval.test_eval (Nox.Parser.parse_string "builtins.toJSON \"\x80\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    Test_eval.test_eval (Nox.Parser.parse_string "builtins.toJSON \"a\xe2\x82\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    Test_eval.test_eval (Nox.Parser.parse_string "builtins.toJSON \"\xc0\xaf\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    Test_eval.test_eval (Nox.Parser.parse_string "builtins.toJSON \"\xed\xa0\x80\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}]
;;

let%expect_test "builtins.derivationStrict" =
  test_parse_and_eval
    {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x86_64-linux"; } |};
  [%expect
    {| { drvPath = "/nix/store/7g5giqf764p3y3zv7a8rqsy9sqqq5kw4-a.drv"; out = "/nix/store/f37kxm5wf98b2s839zaiybv38zil0s40-a"; } |}];
  (* Every attribute but [args] is an environment variable, coerced to a string *)
  test_parse_and_eval
    {|
    derivationStrict {
      name = "a"; builder = "/bin/sh"; system = "x";
      args = [ "-c" "a\nb\"c\\d" 1 ]; x = [ 1 "a" [ true null ] 1.5 ]; y = null; z = false;
      e = "x\ty\r";
    }
    |};
  [%expect
    {| { drvPath = "/nix/store/mskhgbkxq6xp039azrdggw42q81b8k38-a.drv"; out = "/nix/store/j9fkfsqs7kaxy2hjx9b3glhy702277fh-a"; } |}];
  test_parse_and_eval
    {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; x = null; __ignoreNulls = true; } |};
  [%expect
    {| { drvPath = "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv"; out = "/nix/store/0pd4llb3k36fnppfxwp6nlwsxwlv0y2c-a"; } |}];
  (* [__contentAddressed] and [__impure] aren't environment variables, even when false *)
  test_parse_and_eval
    {|
    derivationStrict {
      name = "a"; builder = "/bin/sh"; system = "x";
      __contentAddressed = false; __impure = false; __structuredAttrs = false; __ignoreNulls = false;
    }
    |};
  [%expect
    {| { drvPath = "/nix/store/039myw5v1hd2gz5xmp7k018r6mb24h9y-a.drv"; out = "/nix/store/zf1xl2x6rcqgbpgy4kgc7i68dr5d79cd-a"; } |}]
;;

let%expect_test "builtins.derivationStrict outputs" =
  (* [outputs] is coerced to a string and split, so a list can have spaces in it *)
  test_parse_and_eval
    {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "dev" "out" "b c" ]; } |};
  [%expect
    {| { b = "/nix/store/2rdsrls33am8512dasmv2mh6bvxpid1i-a-b"; c = "/nix/store/zyf24nhsa2cx0vnhcv7qjzxji08c6py4-a-c"; dev = "/nix/store/rs5rlnyj41vl8w7b4ny17p6kfx43fpp5-a-dev"; drvPath = "/nix/store/wyprx9i0bj7hf4xfhf660mz85lznf4l6-a.drv"; out = "/nix/store/xgpwnj13q885z5mnfqnmrd0vimsxvm2d-a"; } |}];
  test_parse_and_eval
    {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = "out dev"; } |};
  [%expect
    {| { dev = "/nix/store/gqlnmlw49vf82if469f34bk8i241y1b9-a-dev"; drvPath = "/nix/store/9i16pgg7s50rmwnb0hj7hkyfjz1fi7lc-a.drv"; out = "/nix/store/p1vvsska9xdy0pgdjfcg0zcn54xsvx9b-a"; } |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "out" ]; } |});
  [%expect
    {|
    error: duplicate derivation output 'out'
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "out" ]; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: duplicate derivation output 'out'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ ]; } |});
  [%expect
    {|
    error: derivation cannot have an empty set of outputs
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ ]; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: derivation cannot have an empty set of outputs")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "a!b" ]; } |});
  [%expect
    {|
    error: path 'cm4xfkhzlw6rgjbif5yr2lbpkrzbkqg7-a-a!b' is not a valid store path: name 'a-a!b' contains illegal character '!'
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "a!b" ]; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: path 'cm4xfkhzlw6rgjbif5yr2lbpkrzbkqg7-a-a!b' is not a valid store path: name 'a-a!b' contains illegal character '!'")
    |}]
;;

let%expect_test "builtins.derivationStrict with structured attributes" =
  test_parse_and_eval
    {|
    derivationStrict {
      name = "a"; builder = "/bin/sh"; system = "x"; __structuredAttrs = true;
      outputs = [ "drv" "x" ]; args = [ "a" 1 ]; __ignoreNulls = true; n = null;
      x = [ 1 "a" { b = null; } 1.5 ];
    }
    |};
  [%expect
    {| { drv = "/nix/store/lqbd8f3ws7px15p7lkxh1r2jlbx801ni-a-drv"; drvPath = "/nix/store/wympayqagjwdfwj9rix2hvbvl3w0g7b2-a.drv"; x = "/nix/store/9sjcc0ssfkfhhk3ci7saw80m9m27cxrg-a-x"; } |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __structuredAttrs = true; outputs = "out"; } |});
  [%expect
    {|
    error: expected a list but found a string
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __structuredAttrs = true; outputs = "out"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: "out"
    (Nox.Diagnostic.Error "1:2: expected a list but found a string")
    |}]
;;

let%expect_test "builtins.derivationStrict with fixed outputs" =
  test_parse_and_eval
    {|
    map (attrs: derivationStrict ({ name = "a"; builder = "/bin/sh"; system = "x"; } // attrs)) [
      { outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="; }
      { outputHash = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"; outputHashAlgo = "sha256"; }
      { outputHash = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"; outputHashAlgo = "sha256"; outputHashMode = "recursive"; }
      { outputHash = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"; outputHashAlgo = "sha256"; outputHashMode = "nar"; }
      { outputHash = "da39a3ee5e6b4b0d3255bfef95601890afd80709"; outputHashAlgo = "sha1"; outputHashMode = "recursive"; }
      { outputHash = "da39a3ee5e6b4b0d3255bfef95601890afd80709"; outputHashAlgo = "sha1"; }
      # An unknown algorithm is ignored
      { outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="; outputHashAlgo = "foo"; }
      # Without [outputHash], [outputHashMode] is only an environment variable
      { outputHashMode = "recursive"; }
    ]
    |};
  [%expect
    {| [ { drvPath = "/nix/store/i95bp44rcz9ki4kkzfjqildcix9533c0-a.drv"; out = "/nix/store/fv16lcs3lf0l78jdd486kp1p9rp2nniz-a"; } { drvPath = "/nix/store/ksclj8iycnc5y0rk6aqydvld304p09ax-a.drv"; out = "/nix/store/fv16lcs3lf0l78jdd486kp1p9rp2nniz-a"; } { drvPath = "/nix/store/1dqg6gw7v1nyz99mmhh4361glxpc3vi8-a.drv"; out = "/nix/store/vvg4vb767vrnsqhb7ih58v4a5gq4iyy4-a"; } { drvPath = "/nix/store/7gfxchq1844f5b3v9a6zhpnyw74sl0i9-a.drv"; out = "/nix/store/vvg4vb767vrnsqhb7ih58v4a5gq4iyy4-a"; } { drvPath = "/nix/store/4z73k650filrsrrgbj9lzd2s1mhwaknr-a.drv"; out = "/nix/store/2lpjzhgcg02p6hclrs814ly9kqn71yf6-a"; } { drvPath = "/nix/store/b7sf3bwy7maljm6hy202ldx45rx7kg55-a.drv"; out = "/nix/store/4rnjjjcr1isxvs51fksmmvrgjzf2p50k-a"; } { drvPath = "/nix/store/9163q8i8yxvfrs0i4yq39z7bca5vvfqi-a.drv"; out = "/nix/store/fv16lcs3lf0l78jdd486kp1p9rp2nniz-a"; } { drvPath = "/nix/store/rwwln1s0l6yd5rz3zabnc5j55ahysxvd-a.drv"; out = "/nix/store/97snpd3r3r9zl10c6hrlvn18q3gkn0yj-a"; } ] |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|
      derivationStrict {
        name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "dev" ];
        outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=";
      }
      |});
  [%expect
    {|
    error: multiple outputs are not supported in fixed-output derivations
        ┌─ «string»:2:7
      1 │
      2 │ ╭        derivationStrict {
      3 │ │          name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "dev" ];
      4 │ │          outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=";
      5 │ │        }
        │ ╰────────^
      6 │
    (Nox.Diagnostic.Error
     "2:7: multiple outputs are not supported in fixed-output derivations")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputHash = ""; } |});
  [%expect
    {|
    error: empty hash requires explicit hash algorithm
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputHash = ""; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: empty hash requires explicit hash algorithm")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|
      derivationStrict {
        name = "a"; builder = "/bin/sh"; system = "x"; outputHashMode = "foo";
        outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=";
      }
      |});
  [%expect
    {|
    error: invalid value 'foo' for 'outputHashMode' attribute
        ┌─ «string»:2:7
      1 │
      2 │ ╭        derivationStrict {
      3 │ │          name = "a"; builder = "/bin/sh"; system = "x"; outputHashMode = "foo";
      4 │ │          outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=";
      5 │ │        }
        │ ╰────────^
      6 │
    (Nox.Diagnostic.Error
     "2:7: invalid value 'foo' for 'outputHashMode' attribute")
    |}]
;;

let%expect_test "builtins.derivationStrict with derivations that depend on others" =
  (* An input derivation is replaced by the hash of the outputs used *)
  test_parse_and_eval
    {|
    let
      a = derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "dev" ]; };
      b = derivationStrict { name = "b"; builder = "/bin/sh"; system = "x"; x = a.dev; y = a.out; };
    in
    derivationStrict { name = "c"; builder = "/bin/sh"; system = "x"; b = b.out; a = a.out; }
    |};
  [%expect
    {| { drvPath = "/nix/store/vk8sqbhj9h5vrh24qmaqhk5q35si1bfp-c.drv"; out = "/nix/store/9mhn95xbmrgfr3wvzb0gjcx9vvjfj6kp-c"; } |}];
  (* A fixed-output input derivation is replaced by the hash of its output's path and
     hash, so how it's fetched doesn't matter *)
  test_parse_and_eval
    {|
    let
      fixed = builder: derivationStrict {
        name = "f"; inherit builder; system = "x";
        outputHash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=";
      };
      use = f: (derivationStrict { name = "b"; builder = "/bin/sh"; system = "x"; src = f.out; }).out;
    in
    [ (use (fixed "/bin/sh")) (use (fixed "/bin/bash")) ]
    |};
  [%expect
    {| [ "/nix/store/5msybpzyj205rlz0vicc8jkmmr4vlwm7-b" "/nix/store/5msybpzyj205rlz0vicc8jkmmr4vlwm7-b" ] |}];
  test_parse_and_eval
    {|
    let
      a = derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; };
      file = builtins.toFile "f" "x";
    in
    derivationStrict {
      name = "b"; builder = "/bin/sh"; system = "x";
      a = builtins.unsafeDiscardOutputDependency a.drvPath; inherit file;
    }
    |};
  [%expect
    {| { drvPath = "/nix/store/vnakvxclkzwxq8m47j8kl4qznsgzfcw9-b.drv"; out = "/nix/store/lyn0cxcbvr9vy9390p76wgc7d3y2ac5f-b"; } |}]
;;

let%expect_test "builtins.derivationStrict contexts" =
  test_parse_and_eval
    {|
    let d = derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; }; in
    [ (builtins.getContext (d.drvPath + d.out))
      (builtins.getContext (builtins.unsafeDiscardOutputDependency (d.drvPath + d.out))) ]
    |};
  [%expect
    {| [ { "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv" = { allOutputs = true; outputs = [ "out" ]; }; } { "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv" = { outputs = [ "out" ]; path = true; }; } ] |}]
;;

let%expect_test "builtins.derivationStrict errors" =
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "drvPath" ]; } |});
  [%expect
    {|
    error: invalid derivation output name 'drvPath'
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "drvPath" ]; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: invalid derivation output name 'drvPath'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __structuredAttrs = true; outputs = [ "drvPath" ]; } |});
  [%expect
    {|
    error: invalid derivation output name 'drvPath'
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __structuredAttrs = true; outputs = [ "drvPath" ]; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: invalid derivation output name 'drvPath'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {|
        let d = derivation { name = "a"; builder = "/bin/sh"; system = "x"; };
        in derivationStrict {
          name = "b"; builder = "/bin/sh"; system = "x";
          foo = builtins.appendContext "" {
            ${builtins.unsafeDiscardStringContext d.drvPath} = { outputs = [ "bogus" ]; };
          };
        }
      |});
  [%expect
    {|
    error: no hash for output 'bogus' of derivation 'b'
        ┌─ «string»:3:12
      2 │            let d = derivation { name = "a"; builder = "/bin/sh"; system = "x"; };
      3 │            in derivationStrict {
        │ ╭─────────────^
      4 │ │            name = "b"; builder = "/bin/sh"; system = "x";
        · │
      7 │ │            };
      8 │ │          }
        │ ╰──────────^
      9 │
    (Nox.Diagnostic.Error "3:12: no hash for output 'bogus' of derivation 'b'")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| derivationStrict { builder = "/bin/sh"; system = "x"; } |});
  [%expect
    {|
    error: attribute 'name' missing
        ┌─ «string»:1:2
      1 │   derivationStrict { builder = "/bin/sh"; system = "x"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: attribute 'name' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| derivationStrict { name = "a"; system = "x"; } |});
  [%expect
    {|
    error: required attribute 'builder' missing
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; system = "x"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: required attribute 'builder' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| derivationStrict { name = "a"; builder = "/bin/sh"; } |});
  [%expect
    {|
    error: required attribute 'system' missing
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:2: required attribute 'system' missing")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a b"; builder = "/bin/sh"; system = "x"; } |});
  [%expect
    {|
    error: invalid derivation name: name 'a b' contains illegal character ' '. Please pass a different 'name'.
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a b"; builder = "/bin/sh"; system = "x"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: invalid derivation name: name 'a b' contains illegal character ' '. Please pass a different 'name'.")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a.drv"; builder = "/bin/sh"; system = "x"; } |});
  [%expect
    {|
    error: derivation names are allowed to end in '.drv' only if they produce a single derivation file
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a.drv"; builder = "/bin/sh"; system = "x"; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: derivation names are allowed to end in '.drv' only if they produce a single derivation file")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __contentAddressed = true; } |});
  [%expect
    {|
    error: experimental Nix feature 'ca-derivations' is disabled; add '--extra-experimental-features ca-derivations' to enable it
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; __contentAddressed = true; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: experimental Nix feature 'ca-derivations' is disabled; add '--extra-experimental-features ca-derivations' to enable it")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; x = {}; } |});
  [%expect
    {|
    error: cannot coerce a set to a string
        ┌─ «string»:1:2
      1 │   derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; x = {}; }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: { }
    (Nox.Diagnostic.Error "1:2: cannot coerce a set to a string")
    |}]
;;

let%expect_test "builtins.derivation" =
  test_parse_and_eval
    {|
    let d = derivation { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "dev" "out" ]; }; in
    {
      inherit (d) drvPath outPath outputName type name;
      names = builtins.attrNames d;
      out = { inherit (d.out) outPath outputName; };
      all = map (o: o.outputName) d.all;
      string = "${d}";
    }
    |};
  [%expect
    {| { all = [ "dev" "out" ]; drvPath = "/nix/store/hir192argjh9c3234d8rj339v9fmd5ay-a.drv"; name = "a"; names = [ "all" "builder" "dev" "drvAttrs" "drvPath" "name" "out" "outPath" "outputName" "outputs" "system" "type" ]; out = { outPath = "/nix/store/90ksfzlr74cn206qhw9a6n7pf1kn2lhh-a"; outputName = "out"; }; outPath = "/nix/store/3zrb4dfagz8y41zp7wq0gda45a1xv5iy-a-dev"; outputName = "dev"; string = "/nix/store/3zrb4dfagz8y41zp7wq0gda45a1xv5iy-a-dev"; type = "derivation"; } |}];
  (* It's lazy: [derivationStrict] is only called for [drvPath] or [outPath] *)
  test_parse_and_eval {| (derivation { }).type |};
  [%expect {| "derivation" |}];
  test_parse_and_eval
    {| (derivation { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ "out" "out" ]; }).name |};
  [%expect {| "a" |}];
  require_does_raise (fun () ->
    test_parse_and_eval
      {| (derivation { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ ]; }).name |});
  [%expect
    {|
    error: 'builtins.head' called on an empty list
        ┌─ «string»:1:3
      1 │   (derivation { name = "a"; builder = "/bin/sh"; system = "x"; outputs = [ ]; }).name
        │    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:3: 'builtins.head' called on an empty list")
    |}]
;;

let%expect_test "builtins.placeholder" =
  test_parse_and_eval {| [ (placeholder "out") (builtins.placeholder "dev") ] |};
  [%expect
    {| [ "/1rz4g4znpzjwh1xymhjpm42vipw92pr73vdgl6xs1hycac8kf2n9" "/02qcpld1y6xhs5gz9bchpxaw0xdhmsp5dv88lh25r2ss44kh8dxz" ] |}]
;;

let%expect_test "builtins.unsafeGetAttrPos" =
  (* Attributes that aren't defined in a file have no position. See test-get-attr-pos.t
     for ones that are. *)
  test_parse_and_eval {| builtins.unsafeGetAttrPos "a" { a = 1; } |};
  [%expect {| null |}];
  test_parse_and_eval {| builtins.unsafeGetAttrPos "b" { a = 1; } |};
  [%expect {| null |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.unsafeGetAttrPos 1 { } |});
  [%expect
    {|
    error: expected a string but found an integer
        ┌─ «string»:1:2
      1 │   builtins.unsafeGetAttrPos 1 { }
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: expected a string but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| builtins.unsafeGetAttrPos "a" 1 |});
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:2
      1 │   builtins.unsafeGetAttrPos "a" 1
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: expected a set but found an integer")
    |}]
;;
