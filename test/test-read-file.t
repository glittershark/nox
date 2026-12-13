builtins.readFile gives the contents of a file:

  $ printf 'hello\nworld\n' > file
  $ nox eval -expr 'builtins.readFile ./file'
  "hello\nworld\n"

  $ touch empty
  $ nox eval -expr 'builtins.readFile ./empty'
  ""

It takes a path, or a string that's an absolute path:

  $ nox eval -expr "builtins.readFile \"$PWD/file\""
  "hello\nworld\n"

Symlinks are followed:

  $ ln -s file link
  $ ln -s nowhere dangling
  $ nox eval -expr 'builtins.readFile ./link'
  "hello\nworld\n"

It reads as many bytes as the file's size, which is 0 for many files in /proc:

  $ nox eval -expr 'builtins.readFile /proc/self/stat'
  ""

Errors show the path with its symlinks resolved:

  $ nox eval -expr 'builtins.readFile ./nope'
  error: path '$TESTCASE_ROOT/nope' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readFile ./nope
      │  ^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readFile ./dangling'
  error: path '$TESTCASE_ROOT/nowhere' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readFile ./dangling
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.readFile ./file/x'
  error: path '$TESTCASE_ROOT/file/x' does not exist
      ┌─ «string»:1:1
    1 │  builtins.readFile ./file/x
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

A file containing a NUL byte can't be a Nix string:

  $ printf 'a\0b' > nul
  $ nox eval -expr 'builtins.readFile ./nul'
  error: the contents of the file '$TESTCASE_ROOT/nul' cannot be represented as a Nix string
      ┌─ «string»:1:1
    1 │  builtins.readFile ./nul
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

Nor can a file that can't be read be read:

  $ touch noperm
  $ chmod 000 noperm
  $ nox eval -expr 'builtins.readFile ./noperm'
  error: opening file '$TESTCASE_ROOT/noperm': Permission denied
      ┌─ «string»:1:1
    1 │  builtins.readFile ./noperm
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
  $ chmod 644 noperm
