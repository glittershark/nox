builtins.pathExists takes a path, or a string that's an absolute path:

  $ mkdir dir
  $ touch file
  $ nox eval -expr '[ (builtins.pathExists ./file) (builtins.pathExists ./dir) (builtins.pathExists ./nope) ]'
  [ true true false ]

  $ nox eval -expr "[ (builtins.pathExists \"$PWD/file\") (builtins.pathExists \"$PWD/nope\") ]"
  [ true false ]

  $ nox eval -expr "builtins.pathExists { outPath = \"$PWD/file\"; }"
  true

  $ nox eval -expr "builtins.pathExists { __toString = _: \"$PWD/file\"; }"
  true

A path under a file doesn't exist:

  $ nox eval -expr 'builtins.pathExists ./file/x'
  false

A symlink that points nowhere exists, but symlinks are followed elsewhere in the path:

  $ ln -s nowhere dangling
  $ ln -s dir dirlink
  $ touch dir/inner
  $ nox eval -expr '[ (builtins.pathExists ./dangling) (builtins.pathExists ./dirlink/inner) ]'
  [ true true ]

A string ending in / or /. has to be a directory, with symlinks followed:

  $ nox eval -expr "map (s: builtins.pathExists \"$PWD/\${s}\") [ \"dir/\" \"dir/.\" \"dirlink/\" \"file/\" \"file/.\" \"dangling/\" ]"
  [ true true true false false false ]

. and .. in a string are resolved before looking at the filesystem, so a path through
something that doesn't exist can exist:

  $ nox eval -expr "map (s: builtins.pathExists \"$PWD/\${s}\") [ \"nope/..\" \"file/..\" \"dir/../file\" \".//file\" ]"
  [ true true true true ]

Strings that aren't absolute paths, and values that aren't strings, are errors:

  $ nox eval -expr 'builtins.pathExists "relative"'
  error: string 'relative' doesn't represent an absolute path
      ┌─ «string»:1:1
    1 │  builtins.pathExists "relative"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = while calling the 'pathExists' builtin
  [1]

  $ nox eval -expr 'builtins.pathExists ""'
  error: string '' doesn't represent an absolute path
      ┌─ «string»:1:1
    1 │  builtins.pathExists ""
      │  ^^^^^^^^^^^^^^^^^^^^^^ 
      = while calling the 'pathExists' builtin
  [1]

  $ nox eval -expr 'builtins.pathExists [ ]'
  error: cannot coerce a list to a string
      ┌─ «string»:1:1
    1 │  builtins.pathExists [ ]
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: [ ]
      = while calling the 'pathExists' builtin
  [1]

So is not being able to check:

  $ mkdir noperm
  $ chmod 000 noperm
  $ nox eval -expr 'builtins.pathExists ./noperm/x'
  error: getting status of '$TESTCASE_ROOT/noperm/x': Permission denied
      ┌─ «string»:1:1
    1 │  builtins.pathExists ./noperm/x
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = while calling the 'pathExists' builtin
  [1]
  $ chmod 755 noperm
