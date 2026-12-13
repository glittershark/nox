#!/usr/bin/env bash
# incremental (a dependency of memtrace_viewer) runs scripts with a #!/bin/bash shebang
# while building, which fails in opam's build sandbox on NixOS. Pin it, in the current
# opam switch, to a copy of its source with opam/incremental-nixos.patch applied. That
# patch also includes the ox repo's macos.patch, which a pin to a directory would skip.
set -euo pipefail

version=v0.18~preview.133.03+642
url=https://github.com/janestreet/incremental/archive/c05bf35c19095235c1317585f007d005a78cd723.tar.gz
sha256=74ec81e398f46a7557909338b7435920c9cc2e48ae7589e9e0dba2b13d226d82

repo=$(cd "$(dirname "$0")/.." && pwd)
src=${1:-$(opam var prefix)/.nox-pins/incremental}

if [ -e "$src" ]; then
  echo "error: $src already exists; pass a different directory" >&2
  exit 1
fi
mkdir -p "$src"

tarball=$(mktemp)
trap 'rm -f "$tarball"' EXIT
curl -fsSL -o "$tarball" "$url"
echo "$sha256  $tarball" | sha256sum --check --quiet

tar -xzf "$tarball" -C "$src" --strip-components=1
patch -d "$src" -p1 <"$repo/opam/incremental-nixos.patch"
opam pin add --yes --no-action "incremental.$version" "$src"
