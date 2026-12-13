builtins.readDir gives the kind of each entry in a directory. Symlinks in it aren't
followed, and anything that isn't a file, directory or symlink is unknown:

  $ mkdir -p d/sub
  $ touch d/file
  $ ln -s file d/link
  $ ln -s nowhere d/dangling
  $ mkfifo d/fifo
  $ nox eval -expr 'builtins.readDir ./d'
  { dangling = "symlink"; fifo = "unknown"; file = "regular"; link = "symlink"; sub = "directory"; }

  $ nox eval -expr 'builtins.readDir ./d/sub'
  { }

It takes a path, or a string that's an absolute path:

  $ nox eval -expr "builtins.readDir \"$PWD/d/\""
  { dangling = "symlink"; fifo = "unknown"; file = "regular"; link = "symlink"; sub = "directory"; }

Symlinks in the path are followed, including the last component, and relative targets
are relative to the directory containing the symlink:

  $ ln -s d dlink
  $ ln -s "$PWD/d" abslink
  $ ln -s ../d/sub d/up
  $ nox eval -expr 'map (p: builtins.attrNames (builtins.readDir p)) [ ./dlink ./abslink ./d/up ]'
  [ [ "dangling" "fifo" "file" "link" "sub" "up" ] [ "dangling" "fifo" "file" "link" "sub" "up" ] [ ] ]

Errors show the path with its symlinks resolved, as far as it exists:

  $ nox eval -expr 'builtins.readDir ./nope'
  error: path '$TESTCASE_ROOT/nope' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readDir ./nope
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readDir ./d/dangling'
  error: path '$TESTCASE_ROOT/d/nowhere' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readDir ./d/dangling
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readDir ./dlink/nope/deeper'
  error: path '$TESTCASE_ROOT/d/nope/deeper' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readDir ./dlink/nope/deeper
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readDir ./d/file/x'
  error: path '$TESTCASE_ROOT/d/file/x' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readDir ./d/file/x
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readDir ./dlink/link'
  error: cannot read directory "$TESTCASE_ROOT/d/file": Not a directory
      ┌─ «string»:1:1
    1 │  builtins.readDir ./dlink/link
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

A cycle of symlinks is an error:

  $ ln -s loop2 loop1
  $ ln -s loop1 loop2
  $ nox eval -expr 'builtins.readDir ./loop1'
  error: infinite symlink recursion in path '$TESTCASE_ROOT/loop1'
      ┌─ «string»:1:1
    1 │  builtins.readDir ./loop1
      │  ^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

So is a directory that can't be read:

  $ mkdir noperm
  $ chmod 000 noperm
  $ nox eval -expr 'builtins.readDir ./noperm'
  error: cannot read directory "$TESTCASE_ROOT/noperm": Permission denied
      ┌─ «string»:1:1
    1 │  builtins.readDir ./noperm
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ chmod 755 noperm
