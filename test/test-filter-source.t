builtins.filterSource adds a file or directory to the store, without what a filter
rejects. The store paths here are the ones that Nix gives.

  $ mkdir -p src/sub src/skip
  $ echo hello > src/a.txt
  $ echo sub > src/sub/b.txt
  $ chmod +x src/sub/b.txt
  $ echo no > src/skip/c
  $ ln -s a.txt src/link
  $ ln -s src dlink

The filter is called with the path and kind of each file under the path:

  $ nox eval -expr 'builtins.filterSource (path: type: builtins.trace "${path} ${type}" true) ./src'
  trace: $TESTCASE_ROOT/src/a.txt regular
  trace: $TESTCASE_ROOT/src/link symlink
  trace: $TESTCASE_ROOT/src/skip directory
  trace: $TESTCASE_ROOT/src/skip/c regular
  trace: $TESTCASE_ROOT/src/sub directory
  trace: $TESTCASE_ROOT/src/sub/b.txt regular
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"

If it returns false for a file, that file is skipped. It isn't called for the files in a
directory that's skipped:

  $ nox eval -expr 'builtins.filterSource (path: type: baseNameOf path != "skip") ./src'
  "/nix/store/xzwrl6il3vq9ic20wrb2y2qam5h9iiab-src"

  $ nox eval -expr 'builtins.filterSource (path: type: builtins.trace path (type != "directory")) ./src'
  trace: $TESTCASE_ROOT/src/a.txt
  trace: $TESTCASE_ROOT/src/link
  trace: $TESTCASE_ROOT/src/skip
  trace: $TESTCASE_ROOT/src/sub
  "/nix/store/51i44pz3klvw6y7hn83gs0a0cpi81vsv-src"

The store path is the same as from builtins.path with that filter:

  $ nox eval -expr '(builtins.filterSource (path: type: true) ./src) == (builtins.path { path = ./src; })'
  true

The string refers to the store path:

  $ nox eval -expr 'builtins.getContext (builtins.filterSource (path: type: true) ./src)'
  { "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src" = { path = true; }; }

The path can be a file, or a string that's an absolute path:

  $ nox eval -expr 'builtins.filterSource (path: type: true) ./src/a.txt'
  "/nix/store/z3n6ml62lc6l9glpaz6fq7fvi2rks9vq-a.txt"

  $ nox eval -expr "builtins.filterSource (path: type: true) \"$PWD/src\""
  "/nix/store/pxsgvsarn05mmy6r1znh8mb4bsi86zsy-src"

Symlinks in the path are followed, but the store path is named after the path as it was
given:

  $ nox eval -expr 'builtins.filterSource (path: type: true) ./dlink'
  "/nix/store/a8pvngjyzmm2w47lphcq3a15nfb3a6mj-dlink"

The filter has to be a function that returns a Boolean:

  $ nox eval -expr 'builtins.filterSource 1 ./src'
  error: expected a function but found an integer
      ┌─ «string»:1:1
    1 │  builtins.filterSource 1 ./src
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

  $ nox eval -expr 'builtins.filterSource (path: type: 1) ./src'
  error: expected a Boolean but found an integer
      ┌─ «string»:1:1
    1 │  builtins.filterSource (path: type: 1) ./src
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

The path has to be a path that exists:

  $ nox eval -expr 'builtins.filterSource (path: type: true) 1'
  error: cannot coerce an integer to a string
      ┌─ «string»:1:1
    1 │  builtins.filterSource (path: type: true) 1
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

  $ nox eval -expr 'builtins.filterSource (path: type: true) ./nope'
  error: path '$TESTCASE_ROOT/nope' does not exist
      ┌─ «string»:1:1
    1 │  builtins.filterSource (path: type: true) ./nope
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
