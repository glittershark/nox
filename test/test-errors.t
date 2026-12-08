Errors are printed to stderr as diagnostics, with the source code they're about, and
nox exits with a non-zero status. Without a terminal, they're not coloured.

Evaluation errors point at the expression that failed:

  $ nox eval -expr 'let x = { a = 1; }; in x.b'
  error: attribute 'b' missing
      ┌─ «string»:1:26
    1 │  let x = { a = 1; }; in x.b
      │                           ^ 
  [1]

  $ nox eval -expr '1 + "a"'
  error: cannot add a string to an integer
      ┌─ «string»:1:1
    1 │  1 + "a"
      │  ^^^^^^^ 
  [1]

Errors from builtins point at the application, and say which builtin it was:

  $ nox eval -expr 'builtins.head [ ]'
  error: 'builtins.head' called on an empty list
      ┌─ «string»:1:1
    1 │  builtins.head [ ]
      │  ^^^^^^^^^^^^^^^^^ 
      = while calling the 'head' builtin
  [1]

Parse errors point at the token where parsing failed:

  $ nox eval -expr '[ 1 2'
  error: syntax error, unexpected end of file
      ┌─ «string»:1:6
    1 │  [ 1 2
      │       ^ 
  [1]

  $ nox eval -expr '{ a = 1; ]'
  error: syntax error, unexpected ']'
      ┌─ «string»:1:10
    1 │  { a = 1; ]
      │           ^ 
  [1]

Errors raised while evaluating things in parallel, like the operands of [+] and the
strict arguments of builtins, are reported in the same way:

  $ nox eval -expr '(assert 1 == 2; 1) + 2'
  error: assertion failed
      ┌─ «string»:1:9
    1 │  (assert 1 == 2; 1) + 2
      │          ^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.compareVersions "1" (builtins.head [ ])'
  error: 'builtins.head' called on an empty list
      ┌─ «string»:1:31
    1 │  builtins.compareVersions "1" (builtins.head [ ])
      │                                ^^^^^^^^^^^^^^^^^ 
      = while calling the 'head' builtin
      = while calling the 'compareVersions' builtin
  [1]

Errors in files show the file's path:

  $ cat > file.nix <<EOF
  > let
  >   f = { x }: x * 2;
  > in
  > f { y = 1; }
  > EOF
  $ nox eval -file file.nix
  error: function called with unexpected argument 'y'
      ┌─ $TESTCASE_ROOT/file.nix:4:1
    2 │    f = { x }: x * 2;
      │        ------ the function is defined here
    3 │  in
    4 │  f { y = 1; }
      │  ^^^^^^^^^^^^ 
  [1]

  $ cat > bad-syntax.nix <<EOF
  > {
  >   a = 1;
  >   b = "unterminated;
  > }
  > EOF
  $ nox eval -file bad-syntax.nix
  error: unterminated string
      ┌─ $TESTCASE_ROOT/bad-syntax.nix:3:7
    3 │    b = "unterminated;
      │        ^ 
  [1]

Errors in imported files point at the imported file:

  $ cat > imported.nix <<EOF
  > { a = 1; }.b
  > EOF
  $ nox eval -expr 'import ./imported.nix'
  error: attribute 'b' missing
      ┌─ $TESTCASE_ROOT/imported.nix:1:12
    1 │  { a = 1; }.b
      │             ^ 
      = while calling the 'import' builtin
  [1]

  $ nox eval -expr 'import ./does-not-exist.nix'
  error: cannot import '$TESTCASE_ROOT/does-not-exist.nix': No such file or directory
      ┌─ «string»:1:1
    1 │  import ./does-not-exist.nix
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = while calling the 'import' builtin
  [1]

Errors that span several lines are shown across them:

  $ cat > multiline.nix <<EOF
  > (x: x)
  > 1
  > 2
  > EOF
  $ nox eval -file multiline.nix
  error: attempt to call something which is not a function but an integer
      ┌─ $TESTCASE_ROOT/multiline.nix:1:1
    1 │ ╭  (x: x)
    2 │ │  1
    3 │ │  2
      │ ╰──^ 
    4 │    
      = value: 1
  [1]

Errors from a function called by autocall point at the file's expression:

  $ cat > autocall.nix <<EOF
  > { x, y }: x + y
  > EOF
  $ nox eval -file autocall.nix -arg x=1
  error: function called without required argument 'y'
      ┌─ $TESTCASE_ROOT/autocall.nix:1:1
    1 │  { x, y }: x + y
      │  ^^^^^^^^^^^^^^^ 
  [1]
