{
  pkgs ? import <nixpkgs> { },
}:

with pkgs;

mkShell {
  buildInputs = [
    gmp
    pkg-config
    just
    # For `just switch`
    opam
    git
    rsync
    unzip
    # For scripts/pin-iter.sh
    curl
    bzip2
    gnupatch
  ];
}
