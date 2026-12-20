  $ echo '1' > one.nix
  $ nox eval -expr 'import ./one.nix'
  1

Importing a directory imports the default.nix file in that directory:

  $ mkdir dir
  $ echo 1 > dir/default.nix
  $ nox eval -expr 'import ./dir'
  1

Paths in a `default.nix` that was imported via its directory are relative to that
directory:

  $ mkdir -p outer/inner
  $ echo 3 > outer/three.nix
  $ cat > outer/inner/default.nix <<EOF
  > import ../three.nix
  > EOF
  $ nox eval -expr 'import ./outer/inner'
  3

Importing a set with an outPath attribute works:

  $ nox eval -expr "import { outPath = \"$(pwd)/one.nix\"; }"
  1
