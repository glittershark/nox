builtins.path adds a file or directory to the store, which for a read-only store is
working out its store path. The store paths here are the ones that Nix gives.

  $ mkdir -p src/sub src/skip
  $ echo hello > src/a.txt
  $ echo sub > src/sub/b.txt
  $ chmod +x src/sub/b.txt
  $ echo no > src/skip/c
  $ ln -s a.txt src/link
  $ ln -s src dlink

The store path is named after the path, and the string refers to it:

  $ nox eval -expr 'builtins.path { path = ./src; }'
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"
  $ nox eval -expr 'builtins.getContext (builtins.path { path = ./src; })'
  { "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src" = { path = true; }; }
  $ nox eval -expr 'builtins.path { path = ./src/a.txt; }'
  "/nix/store/z3n6ml62lc6l9glpaz6fq7fvi2rks9vq-a.txt"

The path can be a string that's an absolute path:

  $ nox eval -expr "builtins.path { path = \"$PWD/src\"; }"
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"

Or it's named name:

  $ nox eval -expr 'builtins.path { path = ./src; name = "foo"; }'
  "/nix/store/42k711mmm1w0hn61qvf3dy445h3rb4xz-foo"

Symlinks in the path are followed, including the last component, but the store path is
still named after the path as it was given:

  $ nox eval -expr 'builtins.path { path = ./dlink; }'
  "/nix/store/a8pvngjyzmm2w47lphcq3a15nfb3a6mj-dlink"
  $ nox eval -expr 'builtins.path { path = ./src/link; }'
  "/nix/store/8jq77abff9kvry5zixm4nlp38cl4jkcf-link"

Without recursive, the store path is made from the hash of a file's contents, not of its
NAR, so the path has to be a regular file:

  $ nox eval -expr 'builtins.path { path = ./src/a.txt; recursive = false; }'
  "/nix/store/fdwm55r4skpypx1gwzb7x69ckav1rv09-a.txt"
  $ nox eval -expr 'builtins.path { path = ./src/a.txt; recursive = false; name = "x"; }'
  "/nix/store/974pyy65p8annw3kp4ibcknbhz1pndwm-x"
  $ nox eval -expr 'builtins.path { path = ./src/a.txt; recursive = true; }'
  "/nix/store/z3n6ml62lc6l9glpaz6fq7fvi2rks9vq-a.txt"
  $ nox eval -expr 'builtins.path { path = ./src; recursive = false; }'
  error: file '$TESTCASE_ROOT/src' is not a regular file
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; recursive = false; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

filter is called with the path and kind of each entry of each directory, in order of
name, and not with the path itself:

  $ nox eval -expr 'builtins.path { path = ./src; filter = path: type: builtins.trace "${path} ${type}" true; }'
  trace: $TESTCASE_ROOT/src/a.txt regular
  trace: $TESTCASE_ROOT/src/link symlink
  trace: $TESTCASE_ROOT/src/skip directory
  trace: $TESTCASE_ROOT/src/skip/c regular
  trace: $TESTCASE_ROOT/src/sub directory
  trace: $TESTCASE_ROOT/src/sub/b.txt regular
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"

What it's false for is left out, along with everything in it:

  $ nox eval -expr 'builtins.path { path = ./src; filter = path: type: baseNameOf path != "skip"; }'
  "/nix/store/xzwrl6il3vq9ic20wrb2y2qam5h9iiab-src"
  $ nox eval -expr 'builtins.path { path = ./src; filter = path: type: builtins.trace path (type != "directory"); }'
  trace: $TESTCASE_ROOT/src/a.txt
  trace: $TESTCASE_ROOT/src/link
  trace: $TESTCASE_ROOT/src/skip
  trace: $TESTCASE_ROOT/src/sub
  "/nix/store/51i44pz3klvw6y7hn83gs0a0cpi81vsv-src"

The filter has to be a function that returns a Boolean:

  $ nox eval -expr 'builtins.path { path = ./src; filter = 1; }'
  error: expected a function but found an integer
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; filter = 1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]
  $ nox eval -expr 'builtins.path { path = ./src; filter = path: type: 1; }'
  error: expected a Boolean but found an integer
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; filter = path: type: 1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

With a sha256, of the NAR, or of the contents without recursive, the store path has to
be the one for that hash:

  $ nox eval -expr 'builtins.path { path = ./src; sha256 = "00vc6pmx1byd3qalmf6cjak0yp6biivk3w485h2lxl446dx4ly60"; }'
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"
  $ nox eval -expr 'builtins.path { path = ./src/a.txt; recursive = false; sha256 = "00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"; }'
  "/nix/store/fdwm55r4skpypx1gwzb7x69ckav1rv09-a.txt"
  $ nox eval -expr 'builtins.path { path = ./src; sha256 = "00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"; }'
  error: store path mismatch in (possibly filtered) path added from '$TESTCASE_ROOT/src'
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; sha256 = "00xyyr3fi8l6hb839bv3f7yb86yjv7xi1cgh1xnhipym4asvb4aq"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
  $ nox eval -expr 'builtins.path { path = ./src; sha256 = ""; }'
  error: store path mismatch in (possibly filtered) path added from '$TESTCASE_ROOT/src'
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; sha256 = ""; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
  $ nox eval -expr 'builtins.path { path = ./src; sha256 = "nope"; }'
  error: hash 'nope' has wrong length for hash algorithm 'sha256'
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; sha256 = "nope"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

Arguments are checked:

  $ nox eval -expr 'builtins.path { }'
  error: missing required 'path' attribute in the first argument to 'builtins.path'
      ┌─ «string»:1:1
    1 │  builtins.path { }
      │  ^^^^^^^^^^^^^^^^^ 
  [1]
  $ nox eval -expr 'builtins.path { path = ./src; foo = 1; }'
  error: unsupported argument 'foo' to 'builtins.path'
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; foo = 1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
  $ nox eval -expr 'builtins.path ./src'
  error: expected a set but found a path
      ┌─ «string»:1:1
    1 │  builtins.path ./src
      │  ^^^^^^^^^^^^^^^^^^^ 
      = value: $TESTCASE_ROOT/src
  [1]
  $ nox eval -expr 'builtins.path { path = 1; }'
  error: cannot coerce an integer to a string
      ┌─ «string»:1:1
    1 │  builtins.path { path = 1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]
  $ nox eval -expr 'builtins.path { path = ./src; name = "a b"; }'
  error: path 'hv6wxpq8hlszl73wi7lql37gc6nxsfcl-a b' is not a valid store path: name 'a b' contains illegal character ' '
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./src; name = "a b"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
  $ nox eval -expr 'builtins.path { path = ./nope; }'
  error: path '$TESTCASE_ROOT/nope' does not exist
      ┌─ «string»:1:1
    1 │  builtins.path { path = ./nope; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
