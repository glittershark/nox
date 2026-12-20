builtins.fetchTarball runs nix-prefetch-url to fetch a tarball, unpack it and add it to
the store. A stand-in for it, which logs its arguments and prints a hash and a store
path, keeps these tests off the network and out of the real store:

  $ mkdir bin
  $ cat > bin/nix-prefetch-url <<'END'
  > #!/bin/sh
  > echo "$@" >> "$LOG"
  > echo 0000000000000000000000000000000000000000000000000001
  > echo /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-$6
  > END
  $ chmod +x bin/nix-prefetch-url
  $ export LOG=$PWD/log
  $ PATH=$PWD/bin:$PATH

It takes a URL, and gives the store path, named "source":

  $ nox eval -expr 'builtins.fetchTarball "https://example.com/a.tar.gz"'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-source"
  $ cat log
  --unpack --print-path --type sha256 --name source -- https://example.com/a.tar.gz

The string refers to the store path:

  $ nox eval -expr 'builtins.getContext (builtins.fetchTarball "https://example.com/a.tar.gz")'
  { "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-source" = { path = true; }; }

Or it takes a set, with a url, and optionally a name:

  $ rm log
  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; name = "foo"; }'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-foo"
  $ cat log
  --unpack --print-path --type sha256 --name foo -- https://example.com/a.tar.gz

An empty name is the last component of the URL:

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; name = ""; }'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a.tar.gz"

A channel: URL is that channel's tarball:

  $ rm log
  $ nox eval -expr 'builtins.fetchTarball "channel:nixos-unstable"'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-source"
  $ cat log
  --unpack --print-path --type sha256 --name source -- https://channels.nixos.org/nixos-unstable/nixexprs.tar.xz

With a sha256, in any format, what's fetched has to have that hash:

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "0000000000000000000000000000000000000000000000000001"; }'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-source"

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "sha256-AQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }'
  "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-source"

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "0000000000000000000000000000000000000000000000000002"; }'
  error: hash mismatch in file downloaded from 'https://example.com/a.tar.gz'
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "0000000000000000000000000000000000000000000000000002"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = specified: sha256-AgAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=
      = got: sha256-AQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=
  [1]

An empty sha256 is a hash of zeros, so that the error says what the hash is:

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = ""; }'
  error: hash mismatch in file downloaded from 'https://example.com/a.tar.gz'
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = ""; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = specified: sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=
      = got: sha256-AQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=
  [1]

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "nope"; }'
  error: hash 'nope' has wrong length for hash algorithm 'sha256'
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = "https://example.com/a.tar.gz"; sha256 = "nope"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

A tarball is fetched once, however many times it's asked for:

  $ rm log
  $ nox eval -expr 'let f = name: builtins.fetchTarball { url = "https://example.com/a.tar.gz"; inherit name; }; in [ (f "a") (f "a") (f "b") ]'
  [ "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a" "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a" "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-b" ]
  $ sort log
  --unpack --print-path --type sha256 --name a -- https://example.com/a.tar.gz
  --unpack --print-path --type sha256 --name b -- https://example.com/a.tar.gz

Arguments are checked:

  $ nox eval -expr 'builtins.fetchTarball { }'
  error: 'url' argument required
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; rev = "abc"; }'
  error: unsupported argument 'rev' to 'fetchTarball'
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = "https://example.com/a.tar.gz"; rev = "abc"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTarball 1'
  error: expected a string but found an integer
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball 1
      │  ^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

  $ nox eval -expr 'builtins.fetchTarball { url = 1; }'
  error: expected a string but found an integer
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = 1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

  $ nox eval -expr 'builtins.fetchTarball { url = "https://example.com/a.tar.gz"; name = "a b"; sha256 = ""; }'
  error: path 'mrlc43by4xlm6cr8163bcqrr712bh2k2-a b' is not a valid store path: name 'a b' contains illegal character ' '
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball { url = "https://example.com/a.tar.gz"; name = "a b"; sha256 = ""; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

When nix-prefetch-url fails, the error is the last line it writes to stderr:

  $ cat > bin/nix-prefetch-url <<'END'
  > #!/bin/sh
  > echo "downloading..." >&2
  > echo "error: unable to download '$8': HTTP error 404" >&2
  > exit 1
  > END
  $ nox eval -expr 'builtins.fetchTarball "https://example.com/a.tar.gz"'
  error: cannot fetch 'https://example.com/a.tar.gz': unable to download 'https://example.com/a.tar.gz': HTTP error 404
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball "https://example.com/a.tar.gz"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

It has to print a hash and a store path:

  $ cat > bin/nix-prefetch-url <<'END'
  > #!/bin/sh
  > echo surprise
  > END
  $ nox eval -expr 'builtins.fetchTarball "https://example.com/a.tar.gz"'
  error: cannot fetch 'https://example.com/a.tar.gz': unexpected output from nix-prefetch-url: 'surprise\n'
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball "https://example.com/a.tar.gz"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

It's an error if nix-prefetch-url isn't there to run:

  $ nox=$(command -v nox)
  $ PATH=$PWD/empty $nox eval -expr 'builtins.fetchTarball "https://example.com/a.tar.gz"'
  error: cannot fetch 'https://example.com/a.tar.gz': cannot run nix-prefetch-url: No such file or directory
      ┌─ «string»:1:1
    1 │  builtins.fetchTarball "https://example.com/a.tar.gz"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
