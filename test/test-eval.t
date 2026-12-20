  $ nox eval -expr 'null'
  null

  $ nox eval -expr 'let z = 7; in (x: y: x + y + z) (1 + 1) (2 + 2)'
  13

Attribute sets, using nix syntax:

  $ nox eval -expr '{}'
  { }

  $ nox eval -expr '{ x = 1; y = 2; }'
  { x = 1; y = 2; }

Attribute names may be quoted, for names that aren't identifiers:

  $ nox eval -expr '{ "not an ident" = 1; }'
  { "not an ident" = 1; }

Attribute sets nest, and their values are arbitrary expressions:

  $ nox eval -expr '{ outer = { inner = 1 + 1; }; }'
  { outer = { inner = 2; }; }

  $ nox eval -expr '{ outer.inner = 1 + 1; }'
  { outer = { inner = 2; }; }

  $ nox eval -expr '{ outer.inner = 1 + 1; outer.inner2 = 4; }'
  { outer = { inner = 2; inner2 = 4; }; }

  $ nox eval -expr 'let attrs = { x = 1; }; in attrs'
  { x = 1; }

For -expr, paths are relative to the current directory:

  $ nox eval -expr './foo'
  $TESTCASE_ROOT/foo

  $ nox eval -expr '../foo'
  /workspace_root/foo

unless they are absolute:

  $ nox eval -expr '/foo/bar/baz'
  /foo/bar/baz

on the other hand, for -file, paths are relative to the directory containing the file:

  $ mkdir -p dir

  $ cat > dir/test-relative.nix <<EOF
  > ./path/relative/to/dir
  > EOF
  $ nox eval -file dir/test-relative.nix
  $TESTCASE_ROOT/dir/path/relative/to/dir

  $ cat > dir/test-dotdot.nix <<EOF
  > ../file
  > EOF
  $ nox eval -file dir/test-dotdot.nix
  $TESTCASE_ROOT/file

If -file is given a directory, it evaluates the `default.nix` file in that directory:

  $ cat > dir/default.nix <<EOF
  > 7
  > EOF
  $ nox eval -f dir
  7

# Evaluating attribute paths

  $ cat > foo.nix <<EOF
  > { x = 4;  
  >   y.z = 7; 
  > }
  > EOF
  $ nox eval -f foo.nix -attr x
  4
  $ nox eval -f foo.nix -attr x.y
  error: expected a set but found an integer
      = value: 4
  [1]
  $ nox eval -f foo.nix -attr y.z
  7
  $ nox eval -f foo.nix -attr z
  error: attribute 'z' missing
  [1]
