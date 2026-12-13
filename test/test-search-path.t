Paths in angle brackets, like <foo/bar>, are looked up in the search path, which comes
from $NIX_PATH. Its entries are separated by colons, and each is either a directory or
prefix=directory:

  $ mkdir -p one two real/sub
  $ echo 1 > one/a.nix
  $ echo 2 > two/a.nix
  $ echo 2 > two/b.nix
  $ touch real/sub/file.nix
  $ ln -s real link

  $ NIX_PATH=$PWD/one:$PWD/two nox eval -expr '[ (import <a.nix>) (import <b.nix>) ]'
  [ 1 2 ]

  $ NIX_PATH=foo=$PWD/real nox eval -expr '[ <foo> <foo/sub> <foo/sub/../sub/file.nix> ]'
  [ $TESTCASE_ROOT/real $TESTCASE_ROOT/real/sub $TESTCASE_ROOT/real/sub/file.nix ]

A prefix only matches whole path components:

  $ NIX_PATH=foo=$PWD/real nox eval -expr '<foobar>'
  error: file 'foobar' was not found in the search path (add it using $NIX_PATH)
      ┌─ «string»:1:1
    1 │  <foobar>
      │  ^^^^^^^^ 
  [1]

Entries can be relative to the current directory, and entries that don't exist are
skipped:

  $ NIX_PATH=/nonexistent:two nox eval -expr '<b.nix>'
  $TESTCASE_ROOT/two/b.nix

Symlinks in the result are resolved:

  $ NIX_PATH=$PWD nox eval -expr '<link/sub>'
  $TESTCASE_ROOT/real/sub

The error for a path that isn't found can be caught with builtins.tryEval:

  $ NIX_PATH= nox eval -expr 'builtins.tryEval <nope>'
  { success = false; value = false; }

The search path is builtins.nixPath. A colon in a URL doesn't separate entries:

  $ NIX_PATH=/a:b=c=d::x=https://example.com/a.tar.gz:channel:nixos-unstable nox eval -expr 'builtins.nixPath'
  [ { path = "/a"; prefix = ""; } { path = "c=d"; prefix = "b"; } { path = "https://example.com/a.tar.gz"; prefix = "x"; } { path = "channel:nixos-unstable"; prefix = ""; } ]

  $ env -u NIX_PATH nox eval -expr 'builtins.nixPath'
  [ ]

<foo> is [__findFile __nixPath "foo"], so either can be replaced in scope:

  $ NIX_PATH= nox eval -expr "let __nixPath = [ { path = $PWD/two; } ]; in <b.nix>"
  $TESTCASE_ROOT/two/b.nix

  $ NIX_PATH= nox eval -expr 'let __findFile = path: name: name; in <foo>'
  "foo"

builtins.findFile takes the search path as a list of sets with a path and an optional
prefix. The path can be a path or a string:

  $ NIX_PATH= nox eval -expr "builtins.findFile [ { path = ./one; } { prefix = \"x\"; path = \"$PWD/two\"; } ] \"x/b.nix\""
  $TESTCASE_ROOT/two/b.nix

  $ NIX_PATH= nox eval -expr 'builtins.findFile [ { prefix = "x"; } ] "a"'
  error: attribute 'path' missing
      ┌─ «string»:1:1
    1 │  builtins.findFile [ { prefix = "x"; } ] "a"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ NIX_PATH= nox eval -expr 'builtins.findFile [ 1 ] "a"'
  error: expected a set but found an integer
      ┌─ «string»:1:1
    1 │  builtins.findFile [ 1 ] "a"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

  $ NIX_PATH= nox eval -expr 'builtins.findFile [ ] 1'
  error: expected a string but found an integer
      ┌─ «string»:1:1
    1 │  builtins.findFile [ ] 1
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

Fetching URLs in the search path isn't implemented yet:

  $ NIX_PATH=x=https://example.invalid/a.tar.gz nox eval -expr '<x>'
  error: TODO: search path entries that are URLs, like 'https://example.invalid/a.tar.gz', aren't implemented
      ┌─ «string»:1:1
    1 │  <x>
      │  ^^^ 
  [1]

<nix/fetchurl.nix> is built in, for when no entry has it. It makes a fixed-output
derivation with Nix's builtin:fetchurl builder:

  $ NIX_PATH= nox eval -expr '(import <nix/fetchurl.nix> { url = "https://example.com/a.tar"; sha256 = "0000000000000000000000000000000000000000000000000000"; }).drvPath'
  "/nix/store/ah81jij6migxh7fv5d76ayws0rfl6h11-a.tar.drv"

  $ NIX_PATH= nox eval -expr 'import <nix/nope.nix>'
  error: cannot import '/__corepkgs__/nope.nix': No such file or directory
      ┌─ «string»:1:1
    1 │  import <nix/nope.nix>
      │  ^^^^^^^^^^^^^^^^^^^^^ 
  [1]

An entry that has it takes precedence:

  $ mkdir -p mynix/nix
  $ echo '"mine"' > mynix/nix/fetchurl.nix
  $ NIX_PATH=$PWD/mynix nox eval -expr 'import <nix/fetchurl.nix>'
  "mine"
