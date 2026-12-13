Coercing a path to a string adds it to the store, and gives its store path. The store is
read-only, so only the path is computed, from the hash of the path's NAR serialisation.

  $ mkdir -p dir/sub
  $ printf 'hello\n' > dir/a.txt
  $ printf '#!/bin/sh\n' > dir/run.sh
  $ chmod +x dir/run.sh
  $ printf x > dir/sub/b
  $ ln -s ../a.txt dir/sub/link
  $ printf plain > file.txt
  $ touch empty

  $ nox eval -expr '"${./file.txt}"'
  "/nix/store/r7isqvv62lmjw32rym5pr6dgiqnvzx1s-file.txt"

  $ nox eval -expr '"${./empty}"'
  "/nix/store/lx5i78a4izwk2qj1nq8rdc07y8zrwy90-empty"

A directory includes its entries, executable bits and symlinks:

  $ nox eval -expr '"${./dir}"'
  "/nix/store/7r94y1n7q489w4rp9575cpz5vkbylb5p-dir"

The path has a context, so that whatever uses it depends on it:

  $ nox eval -expr 'builtins.getContext "${./dir}${./file.txt}"'
  { "/nix/store/7r94y1n7q489w4rp9575cpz5vkbylb5p-dir" = { path = true; }; "/nix/store/r7isqvv62lmjw32rym5pr6dgiqnvzx1s-file.txt" = { path = true; }; }

Adding the same path twice gives the same store path:

  $ nox eval -expr '"${./dir}${./dir}"'
  "/nix/store/7r94y1n7q489w4rp9575cpz5vkbylb5p-dir/nix/store/7r94y1n7q489w4rp9575cpz5vkbylb5p-dir"

Adding a path to a string adds the path to the store, but toString doesn't:

  $ nox eval -expr '"x" + ./file.txt'
  "x/nix/store/r7isqvv62lmjw32rym5pr6dgiqnvzx1s-file.txt"

  $ nox eval -expr 'builtins.toString ./file.txt' | sed "s|$PWD|PWD|"
  "PWD/file.txt"

A symlink is added as a symlink, without following it, even if it points nowhere:

  $ nox eval -expr '"${./dir/sub/link}"'
  "/nix/store/fbi2c5r2mdkqz0ah0a3b97f01zgpscfp-link"

  $ ln -s file.txt filelink
  $ nox eval -expr '"${./filelink}"'
  "/nix/store/w5qycp4yawa59bvjyy439dr8abcnfji1-filelink"

  $ ln -s nowhere dangling
  $ nox eval -expr '"${./dangling}"'
  "/nix/store/i9s602wqnwlz1rz6979x039a1snpz3wf-dangling"

Errors:

  $ nox eval -expr '"${./missing}"' 2>&1 | sed "s|$PWD|PWD|"
  error: path 'PWD/missing' does not exist
      ┌─ «string»:1:4
    1 │  "${./missing}"
      │     ^^^^^^^^^ 

  $ mkfifo fifo
  $ nox eval -expr '"${./fifo}"' 2>&1 | sed "s|$PWD|PWD|"
  error: file 'PWD/fifo' has an unsupported type
      ┌─ «string»:1:4
    1 │  "${./fifo}"
      │     ^^^^^^ 

The name has to be a valid store path name:

  $ name=$(printf 'a%.0s' $(seq 212))
  $ touch $name
  $ nox eval -expr "\"\${./$name}\"" 2>&1 | head -1 | sed "s|$name|NAME|g"
  error: path '1zfphl3ryhzxhzblf9mhbij80bwqfbr9-NAME' is not a valid store path: name 'NAME' must be no longer than 211 characters
