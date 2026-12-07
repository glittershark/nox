  $ echo '1' > one.nix
  $ nox eval -expr 'import ./one.nix'
  1

Importing a directory imports the default.nix file in that directory:

  $ mkdir dir
  $ echo 1 > dir/default.nix
  $ nox eval -expr 'import ./dir'
  1
