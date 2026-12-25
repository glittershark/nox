builtins.fetchTree doesn't fetch anything yet. It takes a set with a narHash, and gives
the store path of the tree with that hash, along with the hash:

  $ nox eval -expr 'builtins.fetchTree { type = "tarball"; url = "https://example.com/a.tar.gz"; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }'
  { narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; outPath = "/nix/store/3p306srz83h9z9v0ma9xcxb8y8cdxkxj-source"; }

outPath refers to the store path:

  $ nox eval -expr 'builtins.getContext (builtins.fetchTree { type = "tarball"; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }).outPath'
  { "/nix/store/3p306srz83h9z9v0ma9xcxb8y8cdxkxj-source" = { path = true; }; }

A rev is given back, with its first 7 characters as shortRev. So is lastModified, with
the same time as lastModifiedDate:

  $ nox eval -expr 'builtins.fetchTree { type = "github"; owner = "NixOS"; repo = "nixpkgs"; rev = "ac62194c3917d5f474c1a844b6fd6da2db95077d"; lastModified = 1767313136; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }'
  { lastModified = 1767313136; lastModifiedDate = "20260102001856"; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; outPath = "/nix/store/3p306srz83h9z9v0ma9xcxb8y8cdxkxj-source"; rev = "ac62194c3917d5f474c1a844b6fd6da2db95077d"; shortRev = "ac62194"; }

A git tree says whether it has submodules, and gives back a revCount:

  $ nox eval -expr 'builtins.fetchTree { type = "git"; url = "https://example.com/a"; revCount = 5; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }'
  { narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; outPath = "/nix/store/3p306srz83h9z9v0ma9xcxb8y8cdxkxj-source"; revCount = 5; submodules = false; }

  $ nox eval -expr '(builtins.fetchTree { type = "git"; submodules = true; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }).submodules'
  true

So are dirtyRev and dirtyShortRev, if both are given, alongside a rev:

  $ nox eval -expr 'builtins.fetchTree { type = "git"; rev = "ac62194c3917d5f474c1a844b6fd6da2db95077d"; dirtyRev = "ac62194c3917d5f474c1a844b6fd6da2db95077d-dirty"; dirtyShortRev = "ac62194-dirty"; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }'
  { dirtyRev = "ac62194c3917d5f474c1a844b6fd6da2db95077d-dirty"; dirtyShortRev = "ac62194-dirty"; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; outPath = "/nix/store/3p306srz83h9z9v0ma9xcxb8y8cdxkxj-source"; rev = "ac62194c3917d5f474c1a844b6fd6da2db95077d"; shortRev = "ac62194"; submodules = false; }

Without a narHash, there's no way to know the store path:

  $ nox eval -expr 'builtins.fetchTree { type = "git"; url = "https://example.com/a"; }'
  error: 'fetchTree' without a 'narHash' is not supported, since nox doesn't fetch trees yet
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; url = "https://example.com/a"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTree "github:a/b"'
  error: 'fetchTree' with a URL is not supported; pass a set with a 'narHash'
      ┌─ «string»:1:1
    1 │  builtins.fetchTree "github:a/b"
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTree { type = "git"; narHash = "nope"; }'
  error: hash 'nope' does not include a type, nor is the type otherwise known from context
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; narHash = "nope"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

Attributes are strings, Booleans or integers that aren't negative:

  $ nox eval -expr 'builtins.fetchTree { type = "git"; url = [ ]; }'
  error: argument 'url' to 'fetchTree' is a list while a string, Boolean or integer is expected
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; url = [ ]; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: [ ]
  [1]

  $ nox eval -expr 'builtins.fetchTree { type = "git"; lastModified = -1; }'
  error: negative value given for 'fetchTree' argument 'lastModified': -1
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; lastModified = -1; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTree { type = "git"; rev = 1; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }'
  error: expected a string but found an integer
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; rev = 1; narHash = "sha256-16KkgfdYqjaeRGBaYsNrhPRRENs0qzkQVUooNHtoy2w="; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: 1
  [1]

A set needs a type, and can't have a name:

  $ nox eval -expr 'builtins.fetchTree { url = "https://example.com/a"; }'
  error: argument 'type' is missing in call to 'fetchTree'
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { url = "https://example.com/a"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]

  $ nox eval -expr 'builtins.fetchTree { type = "git"; name = "a"; }'
  error: argument 'name' isn’t supported in call to 'fetchTree'
      ┌─ «string»:1:1
    1 │  builtins.fetchTree { type = "git"; name = "a"; }
      │  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ 
  [1]
