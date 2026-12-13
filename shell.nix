{
  pkgs ? import <nixpkgs> { },
}:

with pkgs;

mkShell {
  buildInputs = [
    gmp
    # For libcrypto's hashes
    openssl
    pkg-config
    just
    # For `just switch`
    opam
    git
    rsync
    unzip
    autoconf
    which
    # For scripts/pin-iter.sh
    curl
    bzip2
    gnupatch
    # For memtrace_viewer
    libffi
    zlib
  ];
}
