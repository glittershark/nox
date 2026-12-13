open! Core
module Unix = Core_unix
open! Expect_test_helpers_core

let env =
  Nox.Env.create
    ~directory:(File_path.Absolute.of_string "/eval/directory")
    ~store:(Nox.Store.read_only ())
  |> Nox.Env.with_builtins
;;

let par = Parallel.sequential

let nix_eval expr =
  let process =
    (* Newer nix colours its errors whenever CLICOLOR_FORCE is set (as it is in CI), even
       when NO_COLOR is also set. *)
    Unix.create_process_env
      ~prog:"nix-instantiate"
      ~args:[ "--eval"; "--strict"; "--readonly-mode"; "-E"; expr ]
      ~env:(`Override [ "CLICOLOR_FORCE", None ])
      ()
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

let test_eval
  ?(force = true)
  ?(print = true)
  ?compare_against_nix
  ?(loc = Nox.Location.none)
  expr
  =
  let res = Nox.eval ~env par { desc = expr; loc } in
  let res = if force then Nox.Value.deep_force par ~loc res else res in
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

(* Errors are printed as they would be by the CLI, before being re-raised *)
let test_parse_and_eval ?force ?print ?(compare_against_nix = true) expr_string =
  Print_diagnostic.around ~source:expr_string (fun () ->
    let expr = Nox.Parser.parse_string expr_string in
    test_eval
      ?force
      ?print
      ?compare_against_nix:(Option.some_if compare_against_nix expr_string)
      ~loc:expr.loc
      expr.desc)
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
  [%expect {| [ { x = { y = 4; }; } «repeated» 4 ] |}]
;;

let%expect_test "string interpolation" =
  test_parse_and_eval {|
    let x = "seven"; in
    "four plus three is ${x}"
    |};
  [%expect {| "four plus three is seven" |}];
  (* Interpolating paths that exist is tested in test-path-import.t *)
  require_does_raise (fun () ->
    test_parse_and_eval ~compare_against_nix:false {| "the path is: ${./foo}" |});
  [%expect
    {|
    error: path '/eval/directory/foo' does not exist
        ┌─ «string»:1:18
      1 │   "the path is: ${./foo}"
        │                   ^^^^^
    (Nox.Diagnostic.Error "1:18: path '/eval/directory/foo' does not exist")
    |}]
;;

let%expect_test "printing strings" =
  (* [$] is only escaped before [{], where it would start an interpolation *)
  test_parse_and_eval {| [ "$" "\${" "$${" "a$" "a$$b" "$\${" ] |};
  [%expect {| [ "$" "\${" "$\${" "a$" "a$$b" "$\${" ] |}];
  test_parse_and_eval {| [ "\"" "\\" "a\nb" "a\rb" "a\tb" ] |};
  [%expect {| [ "\"" "\\" "a\nb" "a\rb" "a\tb" ] |}];
  test_parse_and_eval {| { "$a" = 1; "\${b}" = 2; "a$" = 3; "\t" = 4; } |};
  [%expect {| { "\t" = 4; "$a" = 1; "\${b}" = 2; "a$" = 3; } |}]
;;

let%expect_test "printing repeated values" =
  (* A non-empty attrset or list that has already been printed is printed as «repeated» *)
  test_parse_and_eval {| let a = { x = 1; }; l = [ 1 ]; in [ a a l l { } { } [ ] [ ] ] |};
  [%expect {| [ { x = 1; } «repeated» [ 1 ] «repeated» { } { } [ ] [ ] ] |}];
  test_parse_and_eval {| let a = { x = { y = 1; }; }; in [ a.x a ] |};
  [%expect {| [ { y = 1; } { x = «repeated»; } ] |}];
  test_parse_and_eval {| rec { a = { inherit b; }; b = { inherit a; }; } |};
  [%expect {| { a = { b = { a = «repeated»; }; }; b = «repeated»; } |}]
;;

let%expect_test "paths" =
  test_parse_and_eval ~compare_against_nix:false "./foo";
  [%expect {| /eval/directory/foo |}];
  test_parse_and_eval ~compare_against_nix:false "../foo";
  [%expect {| /eval/foo |}]
;;

let%expect_test "toJSON" =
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
    test_eval (Nox.Parser.parse_string "builtins.toJSON \"\x80\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    test_eval (Nox.Parser.parse_string "builtins.toJSON \"a\xe2\x82\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    test_eval (Nox.Parser.parse_string "builtins.toJSON \"\xc0\xaf\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}];
  require_does_raise (fun () ->
    test_eval (Nox.Parser.parse_string "builtins.toJSON \"\xed\xa0\x80\"").desc);
  [%expect {| (Nox.Diagnostic.Error "JSON serialization error: invalid UTF-8 string") |}]
;;

let%expect_test "derivationStrict" =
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

let%expect_test "derivationStrict outputs" =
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

let%expect_test "derivationStrict with structured attributes" =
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

let%expect_test "fixed-output derivations" =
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

let%expect_test "derivations that depend on others" =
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

let%expect_test "derivation contexts" =
  test_parse_and_eval
    {|
    let d = derivationStrict { name = "a"; builder = "/bin/sh"; system = "x"; }; in
    [ (builtins.getContext (d.drvPath + d.out))
      (builtins.getContext (builtins.unsafeDiscardOutputDependency (d.drvPath + d.out))) ]
    |};
  [%expect
    {| [ { "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv" = { allOutputs = true; outputs = [ "out" ]; }; } { "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv" = { outputs = [ "out" ]; path = true; }; } ] |}]
;;

let%expect_test "derivationStrict errors" =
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

let%expect_test "derivation" =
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

let%expect_test "printing a derivation" =
  (* Its outputs include itself, which is printed as «repeated» *)
  test_parse_and_eval {| derivation { name = "a"; builder = "/bin/sh"; system = "x"; } |};
  [%expect
    {| { all = [ «repeated» ]; builder = "/bin/sh"; drvAttrs = { builder = "/bin/sh"; name = "a"; system = "x"; }; drvPath = "/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv"; name = "a"; out = «repeated»; outPath = "/nix/store/0pd4llb3k36fnppfxwp6nlwsxwlv0y2c-a"; outputName = "out"; system = "x"; type = "derivation"; } |}]
;;

let%expect_test "comparing derivations" =
  (* Derivations are equal if their [outPath]s are *)
  test_parse_and_eval
    {|
    let
      a = derivation { name = "a"; builder = "/bin/sh"; system = "x"; };
      b = derivation { name = "a"; builder = "/bin/sh"; system = "x"; };
      c = derivation { name = "a"; builder = "/bin/bash"; system = "x"; };
    in
    [ (a == a) (a == b) (a == b // { x = 1; }) (a == c) (a == { type = "derivation"; outPath = a.outPath; }) ]
    |};
  [%expect {| [ true true true false true ] |}]
;;

let%expect_test "placeholder" =
  test_parse_and_eval {| [ (placeholder "out") (builtins.placeholder "dev") ] |};
  [%expect
    {| [ "/1rz4g4znpzjwh1xymhjpm42vipw92pr73vdgl6xs1hycac8kf2n9" "/02qcpld1y6xhs5gz9bchpxaw0xdhmsp5dv88lh25r2ss44kh8dxz" ] |}]
;;

let%expect_test "intersectAttrs" =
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

let%expect_test "adding to a path" =
  test_parse_and_eval {| /foo + "/bar" |};
  [%expect {| /foo/bar |}];
  test_parse_and_eval {| /foo + "bar" |};
  [%expect {| /foobar |}];
  test_parse_and_eval {| /foo + "/" |};
  [%expect {| /foo |}];
  test_parse_and_eval {| /foo + "" |};
  [%expect {| /foo |}];
  test_parse_and_eval {| /foo + "//a//b/" |};
  [%expect {| /foo/a/b |}];
  test_parse_and_eval {| /foo + "/../.." |};
  [%expect {| / |}];
  test_parse_and_eval {| /foo + "/./a/../b" |};
  [%expect {| /foo/b |}];
  test_parse_and_eval {| /. + "a" |};
  [%expect {| /a |}];
  test_parse_and_eval {| /foo + /bar |};
  [%expect {| /foo/bar |}];
  test_parse_and_eval {| /foo + { outPath = "/x"; } |};
  [%expect {| /foo/x |}];
  test_parse_and_eval {| /foo + { __toString = _: "/y"; } |};
  [%expect {| /foo/y |}];
  test_parse_and_eval {| /foo + "/bar" + "/baz" |};
  [%expect {| /foo/bar/baz |}];
  test_parse_and_eval ~compare_against_nix:false {| ./foo + "/bar" |};
  [%expect {| /eval/directory/foo/bar |}];
  require_does_raise (fun () -> test_parse_and_eval {| /foo + 1 |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:2
      1 │   /foo + 1
        │   ^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| /foo + "${builtins.toFile "a" "b"}" |});
  [%expect
    {|
    error: a string that refers to a store path cannot be appended to a path
        ┌─ «string»:1:2
      1 │   /foo + "${builtins.toFile "a" "b"}"
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: a string that refers to a store path cannot be appended to a path")
    |}]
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
  [%expect {| 1 |}];
  (* Builtins are in the outermost lexical scope, so they're also found before [with]s *)
  test_parse_and_eval {| with { true = 1; }; true |};
  [%expect {| true |}];
  test_parse_and_eval {| let true = 1; in with { true = 2; }; true |};
  [%expect {| 1 |}];
  (* ...but they can be shadowed like any other lexical binding *)
  test_parse_and_eval {| let true = 1; in true |};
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

let%expect_test "equal and functions" =
  (* Functions are never equal by themselves, even to themselves *)
  test_parse_and_eval {|let f = x: x; in f == f|};
  [%expect {| false |}];
  (* ...but elements of lists and attrsets are equal if they're the same object *)
  test_parse_and_eval {|let f = x: x; in [ f ] == [ f ]|};
  [%expect {| true |}];
  test_parse_and_eval {|let s = { f = x: x; }; in s == s|};
  [%expect {| true |}];
  test_parse_and_eval {|let s = { f = x: x; }; in s == s // { }|};
  [%expect {| true |}];
  test_parse_and_eval {|let l = [ (x: x) ]; in l == l|};
  [%expect {| true |}];
  (* ...as are the arguments of [elem] *)
  test_parse_and_eval {|let f = x: x; in builtins.elem f [ f ]|};
  [%expect {| true |}];
  (* Selecting, applying and [inherit (s)] make new thunks, which aren't the same object
     even when they evaluate to the same function *)
  test_parse_and_eval {|let s = { f = x: x; }; in s.f == s.f|};
  [%expect {| false |}];
  test_parse_and_eval {|let s = { f = x: x; }; in [ s.f ] == [ s.f ]|};
  [%expect {| false |}];
  test_parse_and_eval
    {|let s = { f = x: x; }; in { inherit (s) f; } == { inherit (s) f; }|};
  [%expect {| false |}];
  test_parse_and_eval {|let f = x: x; id = y: y; in [ f ] == [ (id f) ]|};
  [%expect {| false |}];
  test_parse_and_eval {|let f = x: x; in [ builtins.head ] == [ builtins.head ]|};
  [%expect {| false |}];
  test_parse_and_eval {|let l = [ (x: x) ]; in builtins.elem (builtins.elemAt l 0) l|};
  [%expect {| false |}];
  (* Differences from Nix: an alias in a [let] is a new thunk, rather than the same object
     as what it refers to, and [sort] returns forced elements rather than the original
     thunks *)
  test_parse_and_eval
    ~compare_against_nix:false
    {|let f = x: x; g = f; in [ f ] == [ g ]|};
  [%expect {| false |}];
  test_parse_and_eval
    ~compare_against_nix:false
    {|let id = y: y; l = [ (id (x: x)) ]; in builtins.sort (a: b: false) l == l|};
  [%expect {| false |}]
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
  [%expect
    {|
    error: cannot compare an integer with a string
        ┌─ «string»:1:2
      1 │   1 < "a"
        │   ^^^^^^^
        = values: 1 and "a"
    (Nox.Diagnostic.Error "1:2: cannot compare an integer with a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "true < false");
  [%expect
    {|
    error: cannot compare a Boolean with a Boolean; values of that type are incomparable
        ┌─ «string»:1:1
      1 │  true < false
        │  ^^^^^^^^^^^^
        = values: true and false
    (Nox.Diagnostic.Error
     "1:1: cannot compare a Boolean with a Boolean; values of that type are incomparable")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "{} < {}");
  [%expect
    {|
    error: cannot compare a set with a set; values of that type are incomparable
        ┌─ «string»:1:1
      1 │  {} < {}
        │  ^^^^^^^
        = values: { } and { }
    (Nox.Diagnostic.Error
     "1:1: cannot compare a set with a set; values of that type are incomparable")
    |}]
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
  [%expect
    {|
    error: cannot compare null with null; values of that type are incomparable
        ┌─ «string»:1:1
      1 │  null > null
        │  ^^^^^^^^^^^
        = values: null and null
    (Nox.Diagnostic.Error
     "1:1: cannot compare null with null; values of that type are incomparable")
    |}]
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
  [%expect
    {|
    error: cannot compare a string with an integer
        ┌─ «string»:1:2
      1 │   1 <= "a"
        │   ^^^^^^^^
        = values: "a" and 1
    (Nox.Diagnostic.Error "1:2: cannot compare a string with an integer")
    |}]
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
  [%expect
    {|
    error: cannot compare an integer with a string
        ┌─ «string»:1:2
      1 │   [1] >= ["a"]
        │   ^^^^^^^^^^^^
        = values: 1 and "a"
    (Nox.Diagnostic.Error "1:2: cannot compare an integer with a string")
    |}]
;;

let%expect_test "++" =
  test_parse_and_eval "[ 1 2 ] ++ [ 3 ]";
  [%expect {| [ 1 2 3 ] |}];
  test_parse_and_eval "[ ] ++ [ ]";
  [%expect {| [ ] |}];
  test_parse_and_eval "[ 1 ] ++ [ 2 ] ++ [ 3 ]";
  [%expect {| [ 1 2 3 ] |}];
  test_parse_and_eval "let l = [ 1 ]; in l ++ l";
  [%expect {| [ 1 1 ] |}];
  (* Elements aren't forced *)
  test_parse_and_eval {|builtins.length ([ (throw "a") ] ++ [ 1 ])|};
  [%expect {| 2 |}];
  require_does_raise (fun () -> test_parse_and_eval "[ 1 ] ++ 2");
  [%expect
    {|
    error: expected a list but found an integer
        ┌─ «string»:1:10
      1 │  [ 1 ] ++ 2
        │           ^
        = value: 2
    (Nox.Diagnostic.Error "1:10: expected a list but found an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|"a" ++ [ ]|});
  [%expect
    {|
    error: expected a list but found a string
        ┌─ «string»:1:1
      1 │  "a" ++ [ ]
        │  ^^^
        = value: "a"
    (Nox.Diagnostic.Error "1:1: expected a list but found a string")
    |}]
;;

let%expect_test "//" =
  test_parse_and_eval "{} // {x = 4;}";
  [%expect {| { x = 4; } |}];
  test_parse_and_eval "{y = 5;} // {x = 4;}";
  [%expect {| { x = 4; y = 5; } |}];
  test_parse_and_eval "{x = 5;} // {x = 4;}";
  [%expect {| { x = 4; } |}];
  require_does_raise (fun () -> test_parse_and_eval {| {x = 7;} // "foo"|});
  [%expect
    {|
    error: expected a set but found a string
        ┌─ «string»:1:14
      1 │   {x = 7;} // "foo"
        │               ^^^^^
        = value: "foo"
    (Nox.Diagnostic.Error "1:14: expected a set but found a string")
    |}]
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
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  1 / 0
        │  ^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "1.5 / 0");
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  1.5 / 0
        │  ^^^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "1 / 0.0");
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  1 / 0.0
        │  ^^^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "1 / (-0.0)");
  [%expect
    {|
    error: division by zero
        ┌─ «string»:1:1
      1 │  1 / (-0.0)
        │  ^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: division by zero")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|1.5 + "a"|});
  [%expect
    {|
    error: cannot add a string to a float
        ┌─ «string»:1:1
      1 │  1.5 + "a"
        │  ^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot add a string to a float")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "1.5 * true");
  [%expect
    {|
    error: cannot multiply a float by a Boolean
        ┌─ «string»:1:1
      1 │  1.5 * true
        │  ^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: cannot multiply a float by a Boolean")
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
    {|
    error: integer literal overflow
        ┌─ «string»:1:1
      1 │  9223372036854775808
        │  ^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "1:1: integer literal overflow")
    |}]
;;

let%expect_test "integer overflow" =
  require_does_raise (fun () -> test_parse_and_eval "9223372036854775807 + 1");
  [%expect
    {|
    error: integer overflow in adding 9223372036854775807 + 1
        ┌─ «string»:1:1
      1 │  9223372036854775807 + 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in adding 9223372036854775807 + 1")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "(0 - 9223372036854775807) - 2");
  [%expect
    {|
    error: integer overflow in subtracting -9223372036854775807 - 2
        ┌─ «string»:1:1
      1 │  (0 - 9223372036854775807) - 2
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in subtracting -9223372036854775807 - 2")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "9223372036854775807 * 2");
  [%expect
    {|
    error: integer overflow in multiplying 9223372036854775807 * 2
        ┌─ «string»:1:1
      1 │  9223372036854775807 * 2
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in multiplying 9223372036854775807 * 2")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "3037000500 * 3037000500");
  [%expect
    {|
    error: integer overflow in multiplying 3037000500 * 3037000500
        ┌─ «string»:1:1
      1 │  3037000500 * 3037000500
        │  ^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in multiplying 3037000500 * 3037000500")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval "(0 - 9223372036854775807 - 1) * (0 - 1)");
  [%expect
    {|
    error: integer overflow in multiplying -9223372036854775808 * -1
        ┌─ «string»:1:1
      1 │  (0 - 9223372036854775807 - 1) * (0 - 1)
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in multiplying -9223372036854775808 * -1")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval "(0 - 9223372036854775807 - 1) / (0 - 1)");
  [%expect
    {|
    error: integer overflow in dividing -9223372036854775808 / -1
        ┌─ «string»:1:1
      1 │  (0 - 9223372036854775807 - 1) / (0 - 1)
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:1: integer overflow in dividing -9223372036854775808 / -1")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "(-(0 - 9223372036854775807 - 1))");
  [%expect
    {|
    error: integer overflow in subtracting 0 - -9223372036854775808
        ┌─ «string»:1:2
      1 │  (-(0 - 9223372036854775807 - 1))
        │   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error
     "1:2: integer overflow in subtracting 0 - -9223372036854775808")
    |}];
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
  (* The integer is converted to a float, losing precision *)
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
  [%expect
    {|
    error: attempt to call something which is not a function but an integer
        ┌─ «string»:1:1
      1 │  01.5
        │  ^^^^
        = value: 1
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but an integer")
    |}]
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
  [%expect
    {|
    error: expected a number but found a string
        ┌─ «string»:1:2
      1 │  (-"a")
        │   ^^^^
        = value: "a"
    (Nox.Diagnostic.Error "1:2: expected a number but found a string")
    |}]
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
  [%expect
    {|
    error: function called with unexpected argument 'z'
        ┌─ «string»:2:10
      1 │   let f = { x, y }: x + y; in
        │           --------- the function is defined here
      2 │           f { x = 2; y = 4; z = 8; }
        │           ^^^^^^^^^^^^^^^^^^^^^^^^^^
    (Nox.Diagnostic.Error "2:10: function called with unexpected argument 'z'")
    |}];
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
  [%expect {| 3 |}];
  (* The result takes the rest of the arguments, with their patterns *)
  test_parse_and_eval {| builtins.functionArgs ((x: { a, b ? 1 }: x) 1) |};
  [%expect {| { a = false; b = true; } |}];
  test_parse_and_eval
    {| let f = x: { a, b ? x }: a + b; g = f 1; in [ (g { a = 2; }) (g { a = 2; b = 3; }) ] |};
  [%expect {| [ 3 5 ] |}];
  (* Formals in the arguments given are checked when it's applied to them, as for nested
     lambdas, rather than once it's applied to all of them *)
  require_does_raise (fun () ->
    test_parse_and_eval {| let f = { x }: y: y; g = f { }; in g |});
  [%expect
    {|
    error: function called without required argument 'x'
        ┌─ «string»:1:27
      1 │   let f = { x }: y: y; g = f { }; in g
        │           ---------        ^^^^^
        │           │
        │           the function is defined here
    (Nox.Diagnostic.Error "1:27: function called without required argument 'x'")
    |}]
;;

let%expect_test "+ with strings and attrsets" =
  (* The first operand decides what [+] does. An attrset is coerced to a string, as is the
     second operand after a string. *)
  test_parse_and_eval {| { outPath = "/a"; } + "/b" |};
  [%expect {| "/a/b" |}];
  test_parse_and_eval {| { __toString = self: "x"; } + "y" |};
  [%expect {| "xy" |}];
  test_parse_and_eval {| "/a" + { outPath = "/b"; } |};
  [%expect {| "/a/b" |}];
  test_parse_and_eval {| { outPath = "/a"; } + { outPath = "/b"; } |};
  [%expect {| "/a/b" |}];
  (* Coercion is weak, as for interpolation *)
  require_does_raise (fun () -> test_parse_and_eval {| { outPath = "/a"; } + 1 |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:2
      1 │   { outPath = "/a"; } + 1
        │   ^^^^^^^^^^^^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| "a" + 1 |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:2
      1 │   "a" + 1
        │   ^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:2: cannot coerce an integer to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| { a = 1; } + "b" |});
  [%expect
    {|
    error: cannot coerce a set to a string
        ┌─ «string»:1:2
      1 │   { a = 1; } + "b"
        │   ^^^^^^^^^^^^^^^^
        = value: { a = 1; }
    (Nox.Diagnostic.Error "1:2: cannot coerce a set to a string")
    |}];
  (* Context is kept *)
  test_parse_and_eval
    {| builtins.getContext ({ outPath = builtins.appendContext "/nix/store/00000000000000000000000000000000-a" { "/nix/store/00000000000000000000000000000000-a" = { path = true; }; }; } + "/b") |};
  [%expect {| { "/nix/store/00000000000000000000000000000000-a" = { path = true; }; } |}]
;;

let%expect_test "functors" =
  test_parse_and_eval "{ __functor = self: x: x + 1; } 1";
  [%expect {| 2 |}];
  (* The set is passed as the first argument *)
  test_parse_and_eval "let f = { __functor = self: x: self.n + x; n = 10; }; in f 1";
  [%expect {| 11 |}];
  test_parse_and_eval "let s = { __functor = self: x: self; n = 1; }; in (s 2).n";
  [%expect {| 1 |}];
  (* Over-application *)
  test_parse_and_eval "{ __functor = self: x: y: x + y; } 1 2";
  [%expect {| 3 |}];
  test_parse_and_eval "{ __functor = self: x: { __functor = self: y: x + y; }; } 1 2";
  [%expect {| 3 |}];
  (* Builtins that take a function accept functors *)
  test_parse_and_eval "builtins.map { __functor = self: x: x + 1; } [ 1 2 ]";
  [%expect {| [ 2 3 ] |}];
  test_parse_and_eval "builtins.filter { __functor = self: x: x > 1; } [ 1 2 ]";
  [%expect {| [ 2 ] |}];
  test_parse_and_eval "builtins.all { __functor = self: x: x > 0; } [ 1 2 ]";
  [%expect {| true |}];
  test_parse_and_eval "builtins.mapAttrs { __functor = self: n: v: v + 1; } { a = 1; }";
  [%expect {| { a = 2; } |}];
  require_does_raise (fun () ->
    test_parse_and_eval "{ __functor = self: self.n; n = 5; } 1");
  [%expect
    {|
    error: attempt to call something which is not a function but an integer
        ┌─ «string»:1:1
      1 │  { __functor = self: self.n; n = 5; } 1
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
        = value: 5
        = while calling a functor (an attribute set with a '__functor' attribute)
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but an integer")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "{ a = 1; } 1");
  [%expect
    {|
    error: attempt to call something which is not a function but a set
        ┌─ «string»:1:1
      1 │  { a = 1; } 1
        │  ^^^^^^^^^^^^
        = value: { a = 1; }
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but a set")
    |}]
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

let%expect_test "variables in nested scopes" =
  (* Each kind of scope has a frame: arguments, [let], [with] and [rec] *)
  test_parse_and_eval
    {| (x: let y = 2; in with { z = 3; }; rec { w = x + y + z; v = w; }.v) 1 |};
  [%expect {| 6 |}];
  test_parse_and_eval {| with { a = 1; b = 2; }; with { a = 3; }; [ a b ] |};
  [%expect {| [ 3 2 ] |}];
  test_parse_and_eval
    {| let a = 1; in with { a = 2; }; let b = a; in with { a = 3; }; [ a b ] |};
  [%expect {| [ 1 1 ] |}];
  test_parse_and_eval {| with { true = 1; }; true |};
  [%expect {| true |}];
  test_parse_and_eval {| rec { a = 1; f = a: a; b = f 2; }.b |};
  [%expect {| 2 |}];
  test_parse_and_eval {| with { x = 1; }; { inherit x; } |};
  [%expect {| { x = 1; } |}];
  require_does_raise (fun () -> test_parse_and_eval {| with { }; y |});
  [%expect
    {|
    error: undefined variable 'y'
        ┌─ «string»:1:12
      1 │   with { }; y
        │             ^
    (Nox.Diagnostic.Error "1:12: undefined variable 'y'")
    |}]
;;

let%expect_test "arguments of curried functions" =
  test_parse_and_eval
    {| (a: { b ? a + 1, c ? b * 2 }@args: [ a b c (args.b or 0) ]) 1 { } |};
  [%expect {| [ 1 2 4 0 ] |}];
  test_parse_and_eval
    {| let f = a: { b }: a + b; g = f 1; in [ (g { b = 2; }) (g { b = 3; }) ] |};
  [%expect {| [ 3 4 ] |}];
  (* A builtin applied to too few arguments is a function of the rest *)
  test_parse_and_eval
    {| let g = builtins.foldl' (a: b: a * 10 + b); h = g 1; in [ (g 0 [ 1 2 3 ]) (h [ 2 ]) ] |};
  [%expect {| [ 123 12 ] |}]
;;

let%expect_test "assert" =
  test_parse_and_eval "assert true; 4";
  [%expect {| 4 |}];
  require_does_raise (fun () -> test_parse_and_eval "assert (4 == 7); 4");
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:9
      1 │  assert (4 == 7); 4
        │          ^^^^^^
    (Nox.Diagnostic.Error "1:9: assertion failed")
    |}]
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
  [%expect
    {|
    error: attribute 'b' missing
        ┌─ «string»:1:13
      1 │   { a = 1; }.${"b"}
        │              ^^^^^^
    (Nox.Diagnostic.Error "1:13: attribute 'b' missing")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| { ${1} = 1; } |});
  [%expect
    {|
    error: cannot coerce an integer to a string
        ┌─ «string»:1:6
      1 │   { ${1} = 1; }
        │       ^
        = value: 1
    (Nox.Diagnostic.Error "1:6: cannot coerce an integer to a string")
    |}]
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
  [%expect
    {|
    error: cannot coerce null to a string
        ┌─ «string»:1:15
      1 │   { a = 1; }.${null}
        │                ^^^^
        = value: null
    (Nox.Diagnostic.Error "1:15: cannot coerce null to a string")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {| { a = 1; } ? ${null} |});
  [%expect
    {|
    error: cannot coerce null to a string
        ┌─ «string»:1:17
      1 │   { a = 1; } ? ${null}
        │                  ^^^^
        = value: null
    (Nox.Diagnostic.Error "1:17: cannot coerce null to a string")
    |}];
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
  [%expect
    {|
    error: undefined variable 'y'
        ┌─ «string»:1:31
      1 │   rec { x = "y"; ${x} = 1; z = y; }
        │                                ^
    (Nox.Diagnostic.Error "1:31: undefined variable 'y'")
    |}]
;;

let%expect_test "dynamic attrs already defined" =
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = 1; ${k} = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:27
      1 │   let k = "a"; in { a = 1; ${k} = 2; }
        │                            ^^^^
    (Nox.Diagnostic.Error "1:27: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k} = 2; a = 1; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:20
      1 │   let k = "a"; in { ${k} = 2; a = 1; }
        │                     ^^^^
    (Nox.Diagnostic.Error "1:20: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k} = 1; ${k} = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:30
      1 │   let k = "a"; in { ${k} = 1; ${k} = 2; }
        │                               ^^^^
    (Nox.Diagnostic.Error "1:30: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a.b = 1; ${k}.c = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:29
      1 │   let k = "a"; in { a.b = 1; ${k}.c = 2; }
        │                              ^^^^
    (Nox.Diagnostic.Error "1:29: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { ${k}.b = 1; ${k}.c = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:32
      1 │   let k = "a"; in { ${k}.b = 1; ${k}.c = 2; }
        │                                 ^^^^
    (Nox.Diagnostic.Error "1:32: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = { b = 1; }; ${k}.c = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:36
      1 │   let k = "a"; in { a = { b = 1; }; ${k}.c = 2; }
        │                                     ^^^^
    (Nox.Diagnostic.Error "1:36: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in rec { a = 1; ${k} = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:31
      1 │   let k = "a"; in rec { a = 1; ${k} = 2; }
        │                                ^^^^
    (Nox.Diagnostic.Error "1:31: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "k"; in { inherit k; ${k} = 1; } |});
  [%expect
    {|
    error: dynamic attribute 'k' already defined
        ┌─ «string»:1:31
      1 │   let k = "k"; in { inherit k; ${k} = 1; }
        │                                ^^^^
    (Nox.Diagnostic.Error "1:31: dynamic attribute 'k' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in let a = 1; b.${k} = 2; b.a = 3; in b |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:31
      1 │   let k = "a"; in let a = 1; b.${k} = 2; b.a = 3; in b
        │                                ^^^^
    (Nox.Diagnostic.Error "1:31: dynamic attribute 'a' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "b"; in { a.${k} = 1; a.b = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'b' already defined
        ┌─ «string»:1:22
      1 │   let k = "b"; in { a.${k} = 1; a.b = 2; }
        │                       ^^^^
    (Nox.Diagnostic.Error "1:22: dynamic attribute 'b' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "b"; in { a.${k}.c = 1; a.${k}.d = 2; } |});
  [%expect
    {|
    error: dynamic attribute 'b' already defined
        ┌─ «string»:1:36
      1 │   let k = "b"; in { a.${k}.c = 1; a.${k}.d = 2; }
        │                                     ^^^^
    (Nox.Diagnostic.Error "1:36: dynamic attribute 'b' already defined")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {| let k = "a"; in { a = 1; ${k} = 2; }.a |});
  [%expect
    {|
    error: dynamic attribute 'a' already defined
        ┌─ «string»:1:27
      1 │   let k = "a"; in { a = 1; ${k} = 2; }.a
        │                            ^^^^
    (Nox.Diagnostic.Error "1:27: dynamic attribute 'a' already defined")
    |}];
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
    error: attribute 'x' already defined
        ┌─ «string»:1:26
      1 │   let x = 1; in { inherit x; x = 2; }
        │                           ^
    (Nox.Diagnostic.Error "1:26: attribute 'x' already defined")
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
  [%expect
    {|
    error: attempt to call something which is not a function but an integer
        ┌─ «string»:1:1
      1 │  builtins.sub 10 3 2
        │  ^^^^^^^^^^^^^^^^^^^
        = value: 7
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but an integer")
    |}]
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
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:21
      1 │  (x: y: y) 1 (assert false; 2)
        │                      ^^^^^
    (Nox.Diagnostic.Error "1:21: assertion failed")
    |}];
  require_does_raise (fun () -> test_parse_and_eval "builtins.sub 1 (assert false; 2)");
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:24
      1 │  builtins.sub 1 (assert false; 2)
        │                         ^^^^^
    (Nox.Diagnostic.Error "1:24: assertion failed")
    |}];
  require_does_raise (fun () ->
    test_parse_and_eval {|builtins.substring 0 (assert false; 1) "abc"|});
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:30
      1 │  builtins.substring 0 (assert false; 1) "abc"
        │                               ^^^^^
    (Nox.Diagnostic.Error "1:30: assertion failed")
    |}]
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
  [%expect
    {|
    error: assertion failed
        ┌─ «string»:1:11
      1 │  [ (assert false; 1) ]
        │            ^^^^^
    (Nox.Diagnostic.Error "1:11: assertion failed")
    |}]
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

let%expect_test "or as an attribute name" =
  test_parse_and_eval "{ or = 1; }";
  [%expect {| { or = 1; } |}];
  test_parse_and_eval "{ or = 1; }.or";
  [%expect {| 1 |}];
  test_parse_and_eval "{ a.or = 1; or.b = 2; }";
  [%expect {| { a = { or = 1; }; or = { b = 2; }; } |}];
  test_parse_and_eval "{ or = 1; } ? or";
  [%expect {| true |}];
  test_parse_and_eval "let x = { or = { or = 1; }; }; in x.or.or";
  [%expect {| 1 |}];
  test_parse_and_eval "let x = { or = 1; }; in x.or or 3";
  [%expect {| 1 |}];
  test_parse_and_eval "let x = { }; in x.or or 3";
  [%expect {| 3 |}];
  test_parse_and_eval "let x = { or = 1; }; in { inherit (x) or; }";
  [%expect {| { or = 1; } |}];
  test_parse_and_eval "let or = 1; in { inherit or; }";
  [%expect {| { or = 1; } |}];
  test_parse_and_eval {|{ "or" = 1; }|};
  [%expect {| { or = 1; } |}]
;;

let%expect_test "selection with a default" =
  test_parse_and_eval "{ a = 1; }.a or 2";
  [%expect {| 1 |}];
  test_parse_and_eval "{ a = 1; }.b or 2";
  [%expect {| 2 |}];
  test_parse_and_eval "{ a.b = 1; }.a.c or 2";
  [%expect {| 2 |}];
  (* The default is used if the value isn't an attrset, at any step *)
  test_parse_and_eval {|true._type or ""|};
  [%expect {| "" |}];
  test_parse_and_eval "{ a = 1; }.a.b or 2";
  [%expect {| 2 |}];
  test_parse_and_eval "{ a = true; }.a.b.c or 3";
  [%expect {| 3 |}];
  test_parse_and_eval "let x = 1; in x.a.b or (x + 1)";
  [%expect {| 2 |}];
  (* The default isn't evaluated unless it's used *)
  test_parse_and_eval {|{ a = 1; }.a or (throw "unused")|};
  [%expect {| 1 |}];
  (* Errors from evaluating the value aren't replaced by the default *)
  require_does_raise (fun () -> test_parse_and_eval {|(throw "oh no").a or 1|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:2
      1 │  (throw "oh no").a or 1
        │   ^^^^^^^^^^^^^
        = oh no
    (Nox.Diagnostic.Error "1:2: an error was thrown with the following message")
    |}];
  require_does_raise (fun () -> test_parse_and_eval {|{ a = throw "oh no"; }.a.b or 1|});
  [%expect
    {|
    error: an error was thrown with the following message
        ┌─ «string»:1:7
      1 │  { a = throw "oh no"; }.a.b or 1
        │        ^^^^^^^^^^^^^
        = oh no
    (Nox.Diagnostic.Error "1:7: an error was thrown with the following message")
    |}];
  (* Without a default, the value must be an attrset *)
  require_does_raise (fun () -> test_parse_and_eval "{ a = 1; }.a.b");
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  { a = 1; }.a.b
        │  ^^^^^^^^^^^^
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    |}]
;;

let%expect_test "error locations" =
  let test expr = require_does_raise (fun () -> test_parse_and_eval expr) in
  (* Selecting from something that isn't a set points at the expression for it *)
  test "let a = { b = 1; }; in a.b.c";
  test "({ x }: x) 1";
  (* Attribute names *)
  test "{ a = 1; a.b = 2; }.a";
  test "let x = { }; in { inherit (x) y; }.y";
  test "{ inherit nope; }.nope";
  test {|{ }."a\nb"|};
  (* User text, which can be several lines, is in a note *)
  test {|abort "line one\nline two"|};
  [%expect
    {|
    error: expected a set but found an integer
        ┌─ «string»:1:24
      1 │  let a = { b = 1; }; in a.b.c
        │                         ^^^
        = value: 1
    (Nox.Diagnostic.Error "1:24: expected a set but found an integer")
    error: expected a set but found an integer
        ┌─ «string»:1:1
      1 │  ({ x }: x) 1
        │  ^^^^^^^^^^^^
        │  ││
        │  │the function is defined here
        = value: 1
    (Nox.Diagnostic.Error "1:1: expected a set but found an integer")
    error: attribute 'a' already defined
        ┌─ «string»:1:10
      1 │  { a = 1; a.b = 2; }.a
        │    -      ^
        │    │
        │    also defined here
    (Nox.Diagnostic.Error "1:10: attribute 'a' already defined")
    error: attribute 'y' missing
        ┌─ «string»:1:31
      1 │  let x = { }; in { inherit (x) y; }.y
        │                                ^
    (Nox.Diagnostic.Error "1:31: attribute 'y' missing")
    error: undefined variable 'nope'
        ┌─ «string»:1:11
      1 │  { inherit nope; }.nope
        │            ^^^^
    (Nox.Diagnostic.Error "1:11: undefined variable 'nope'")
    error: attribute 'a\nb' missing
        ┌─ «string»:1:5
      1 │  { }."a\nb"
        │      ^^^^^^
    (Nox.Diagnostic.Error "1:5: attribute 'a\\nb' missing")
    error: evaluation aborted with the following error message
        ┌─ «string»:1:1
      1 │  abort "line one\nline two"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^
        = line one
          line two
    (Nox.Diagnostic.Error
     "1:1: evaluation aborted with the following error message")
    |}]
;;

let%expect_test "error messages are one line" =
  let test expr = require_does_raise (fun () -> test_parse_and_eval expr) in
  (* Values are described in notes *)
  test "[ 1 2 ] 3";
  (* Names are quoted, with newlines escaped *)
  test {|{ }."a\nb"|};
  (* User text, which can be several lines, is in a note *)
  test {|abort "line one\nline two"|};
  [%expect
    {|
    error: attempt to call something which is not a function but a list
        ┌─ «string»:1:1
      1 │  [ 1 2 ] 3
        │  ^^^^^^^^^
        = value: [ 1 2 ]
    (Nox.Diagnostic.Error
     "1:1: attempt to call something which is not a function but a list")
    error: attribute 'a\nb' missing
        ┌─ «string»:1:5
      1 │  { }."a\nb"
        │      ^^^^^^
    (Nox.Diagnostic.Error "1:5: attribute 'a\\nb' missing")
    error: evaluation aborted with the following error message
        ┌─ «string»:1:1
      1 │  abort "line one\nline two"
        │  ^^^^^^^^^^^^^^^^^^^^^^^^^^
        = line one
          line two
    (Nox.Diagnostic.Error
     "1:1: evaluation aborted with the following error message")
    |}]
;;

module%test Lang_tests = struct
  let%expect_test "lang tests" =
    let () = Dynamic.set_root Nox.Config.print_traces false in
    (* Sorted, since readdir order depends on the filesystem *)
    let files =
      ref (Stdlib.Sys.readdir "lang" |> Array.to_list |> List.sort ~compare:String.compare)
    in
    let cwd = Unix.getcwd () in
    let env =
      Nox.Env.create
        ~directory:(File_path.Absolute.of_string (cwd ^/ "lang"))
        ~store:(Nox.Store.read_only ())
      |> Nox.Env.with_builtins
    in
    while
      match !files with
      | [] -> false
      | file :: rest when String.is_suffix file ~suffix:".nix" ->
        files := rest;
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
            (match
               File_path.Absolute.of_string (cwd ^/ path)
               |> Nox.Parser.parse_file
               |> Nox.eval ~env par
               |> Nox.Value.deep_force par ~loc:Nox.Location.none
             with
             | value -> Ok value
             | exception Nox.Diagnostic.Error diagnostic ->
               Error
                 (Nox.Report.to_string_compact
                    ~display_path:Print_diagnostic.display_path
                    diagnostic)
             | exception exn -> Error (Exn.to_string exn))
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
                [%message "Unexpected error" (path : Filename.t) (err : string)]);
           true
         | `Fail ->
           (* These fail in Nix only because they exceed its call depth limit, which nox
              doesn't have *)
           let exceeds_call_depth () =
             let err_path = String.chop_suffix_exn path ~suffix:".nix" ^ ".err.exp" in
             Stdlib.Sys.file_exists err_path
             && String.is_substring
                  (In_channel.read_all err_path)
                  ~substring:"max-call-depth exceeded"
           in
           (match force result with
            | Error _ -> ()
            | Ok _ when exceeds_call_depth () -> ()
            | Ok value ->
              print_cr
                ~cr:CR_soon
                ~hide_positions:true
                ~hide_paths:true
                [%message "Unexpected ok" (path : Filename.t) (value : Nox.Value.t)]);
           true
         | `None -> false)
      | _ :: rest ->
        files := rest;
        true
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
        (value (Attrs ((attrs ((set (Thunk (Attrs ((attrs ((b (Integer 2))))))))))))))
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
        (path eval-okay-arithmetic.nix)
        (err "lib.nix:LINE:COL: error: undefined variable 'add'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrnames.nix)
        (err
         "eval-okay-attrnames.nix:LINE:COL: error: attribute 'getAttr' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-attrs2.nix)
        (err "eval-okay-attrs2.nix:LINE:COL: error: attribute 'getAttr' missing"))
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
        (path eval-okay-break.nix)
        (err "eval-okay-break.nix:LINE:COL: error: attribute 'break' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-add.nix)
        (err "eval-okay-builtins-add.nix:LINE:COL: error: attribute 'add' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-builtins-dirOf.nix)
        (err
         "eval-okay-builtins-dirOf.nix:LINE:COL: error: undefined variable 'dirOf'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path     eval-okay-builtins.nix)
        (expected foo)
        (actual   "\"\""))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-closure.nix)
        (err "lib.nix:LINE:COL: error: undefined variable 'lessThan'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-context-introspection.nix)
        (err
         "eval-okay-context-introspection.nix:LINE:COL: error: attribute 'addDrvOutputDependencies' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-curpos.nix)
        (err "eval-okay-curpos.nix:LINE:COL: error: undefined variable '__curPos'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-deprecate-cursed-or.nix)
        (err
         "eval-okay-deprecate-cursed-or.nix:LINE:COL: error: syntax error, unexpected 'or'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-flake-ref-to-string.nix)
        (err
         "eval-okay-flake-ref-to-string.nix:LINE:COL: error: attribute 'flakeRefToString' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-float.nix)
        (err "eval-okay-float.nix:LINE:COL: error: attribute 'add' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-floor-ceil.nix)
        (err "eval-okay-floor-ceil.nix:LINE:COL: error: attribute 'floor' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML-timestamps.nix)
        (err
         "eval-okay-fromTOML-timestamps.nix:LINE:COL: error: attribute 'fromTOML' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromTOML.nix)
        (err
         "eval-okay-fromTOML.nix:LINE:COL: error: attribute 'fromTOML' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson-escapes.nix)
        (err
         "eval-okay-fromjson-escapes.nix:LINE:COL: error: attribute 'fromJSON' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-fromjson.nix)
        (err
         "eval-okay-fromjson.nix:LINE:COL: error: attribute 'fromJSON' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-functionargs.nix)
        (err
         "eval-okay-getattrpos-functionargs.nix:LINE:COL: error: attribute 'unsafeGetAttrPos' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos-undefined.nix)
        (err
         "eval-okay-getattrpos-undefined.nix:LINE:COL: error: attribute 'unsafeGetAttrPos' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-getattrpos.nix)
        (err
         "eval-okay-getattrpos.nix:LINE:COL: error: attribute 'unsafeGetAttrPos' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-hashfile.nix)
        (err
         "eval-okay-hashfile.nix:LINE:COL: error: attribute 'hashFile' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-home-path-warn.nix)
        (err
         "eval-okay-home-path-warn.nix:LINE:COL: error: unexpected character '~'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-import.nix)
        (err
         "eval-okay-import.nix:LINE:COL: error: undefined variable 'scopedImport'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-inherit-attr-pos.nix)
        (err
         "eval-okay-inherit-attr-pos.nix:LINE:COL: error: attribute 'unsafeGetAttrPos' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Wrong result"
        (path eval-okay-inherit-from.nix)
        (expected
         "[ 1 2 { __overrides = { y = { d = [ ]; }; }; c = [ ]; d = 4; x = { c = [ ]; }; y = \194\171repeated\194\187; } { inner = { c = 3; d = 4; }; } ]")
        (actual
         "[ 1 2 { __overrides = { y = { d = [ ]; }; }; c = [ ]; d = 4; x = { c = [ ]; }; } { inner = { c = 3; }; } ]"))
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
        (err
         "eval-okay-parse-flake-ref.nix:LINE:COL: error: attribute 'parseFlakeRef' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path-string-interpolation.nix)
        (err
         "eval-okay-path-string-interpolation.nix:LINE:COL: error: unexpected character '~'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-path.nix)
        (err "eval-okay-path.nix:LINE:COL: error: attribute 'path' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-pathexists.nix)
        (err
         "eval-okay-pathexists.nix:LINE:COL: error: attribute 'toPath' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Skipped test" (file eval-okay-print.skip.nix))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir-symlinked-directory.nix)
        (err
         "eval-okay-readDir-symlinked-directory.nix:LINE:COL: error: attribute 'readDir' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readDir.nix)
        (err "eval-okay-readDir.nix:LINE:COL: error: attribute 'readDir' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readFileType.nix)
        (err
         "eval-okay-readFileType.nix:LINE:COL: error: attribute 'readFileType' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-readfile.nix)
        (err
         "eval-okay-readfile.nix:LINE:COL: error: attribute 'readFile' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-regrettable-rec-attrset-merge.nix)
        (err
         "eval-okay-regrettable-rec-attrset-merge.nix:LINE:COL: error: undefined variable 'c'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-search-path.nix)
        (err
         "eval-okay-search-path.nix:LINE:COL: error: TODO: the built-in files in <...>, like 'fetchurl.nix', aren't implemented"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-sort.nix)
        (err "eval-okay-sort.nix:LINE:COL: error: undefined variable 'lessThan'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-splitversion.nix)
        (err
         "eval-okay-splitversion.nix:LINE:COL: error: attribute 'splitVersion' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-strings-as-attrs-names.nix)
        (err
         "eval-okay-strings-as-attrs-names.nix:LINE:COL: error: attribute 'getAttr' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-symlink-resolution.nix)
        (err
         "eval-okay-symlink-resolution.nix:LINE:COL: error: cannot import 'overlay.nix': No such file or directory"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml.nix)
        (err "eval-okay-toxml.nix:LINE:COL: error: attribute 'toXML' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-toxml2.nix)
        (err "eval-okay-toxml2.nix:LINE:COL: error: attribute 'toXML' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-types.nix)
        (err "eval-okay-types.nix:LINE:COL: error: undefined variable 'typeOf'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-default.nix)
        (err
         "eval-okay-url-literal-default.nix:LINE:COL: error: syntax error, unexpected '//'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-url-literal-warn.nix)
        (err
         "eval-okay-url-literal-warn.nix:LINE:COL: error: syntax error, unexpected '//'"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-versions.nix)
        (err
         "eval-okay-versions.nix:LINE:COL: error: attribute 'parseDrvName' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation.nix)
        (err
         "eval-okay-warn-indentation.nix:LINE:COL: error: attribute 'warn' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-warn-indentation2.nix)
        (err
         "eval-okay-warn-indentation2.nix:LINE:COL: error: attribute 'warn' missing"))
      (* CR-soon require-failed: test_eval.ml:LINE:COL.
         Do not 'X' this CR; instead make the required property true,
         which will make the CR disappear.  For more information, see
         [Expect_test_helpers_base.require]. *)
      ("Unexpected error"
        (path eval-okay-zipAttrsWith.nix)
        (err
         "eval-okay-zipAttrsWith.nix:LINE:COL: error: attribute 'zipAttrsWith' missing"))
      |}]
  ;;
end
