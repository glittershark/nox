builtins.storePath takes a path in the store, and gives it as a string that refers to
its store path. The path doesn't have to exist:

  $ nox eval -expr 'builtins.storePath /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"

  $ nox eval -expr 'builtins.getContext (builtins.storePath /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo)'
  { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; }

It takes a string that's an absolute path too:

  $ nox eval -expr 'builtins.storePath "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"

A path inside a store path refers to the store path that it's in:

  $ nox eval -expr 'builtins.storePath /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/bin/sh'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/bin/sh"

  $ nox eval -expr 'builtins.getContext (builtins.storePath /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/bin/sh)'
  { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; }

Symlinks are followed:

  $ ln -s /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo link
  $ ln -s /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/bin sublink
  $ nox eval -expr 'builtins.storePath ./link'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"

  $ nox eval -expr 'builtins.storePath ./sublink'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo/bin"

A string's context is kept:

  $ nox eval -expr 'builtins.getContext (builtins.storePath (builtins.appendContext "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" { "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar" = { path = true; }; }))'
  { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo" = { path = true; }; "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bar" = { path = true; }; }

It's an error if the path isn't in the store:

  $ nox eval -expr 'builtins.storePath /tmp'
  error: path '/tmp' is not in the Nix store
      ┌─ «string»:1:1
    1 │  builtins.storePath /tmp
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ ln -s /tmp tmplink
  $ nox eval -expr 'builtins.storePath ./tmplink'
  error: path '/tmp' is not in the Nix store
      ┌─ «string»:1:1
    1 │  builtins.storePath ./tmplink
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.storePath /nix/store'
  error: path '/nix/store' is not in the Nix store
      ┌─ «string»:1:1
    1 │  builtins.storePath /nix/store
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

Or if it's in the store directory, but not in a store path:

  $ nox eval -expr 'builtins.storePath /nix/store/foo/bar'
  error: path '/nix/store/foo/bar' is not a valid store path
      ┌─ «string»:1:1
    1 │  builtins.storePath /nix/store/foo/bar
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

It has to be a path, or a string that's an absolute path:

  $ nox eval -expr 'builtins.storePath 1'
  error: cannot coerce an integer to a string
      ┌─ «string»:1:1
    1 │  builtins.storePath 1
      │  ^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]
