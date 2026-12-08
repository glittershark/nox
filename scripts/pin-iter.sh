#!/usr/bin/env bash
# iter 1.9 (a dependency of grace) doesn't compile under OxCaml. Pin it, in the current
# opam switch, to a copy of its source with opam/iter-1.9-oxcaml.patch applied.
set -euo pipefail

url=https://github.com/c-cube/iter/releases/download/v1.9/iter-1.9.tbz
sha256=dba9e5bb152e0d0db0054c36b2a9476747a284a7738f15f1195a3e2035c7e968

repo=$(cd "$(dirname "$0")/.." && pwd)
src=${1:-$(opam var prefix)/.nox-pins/iter}

if [ -e "$src" ]; then
  echo "error: $src already exists; pass a different directory" >&2
  exit 1
fi
mkdir -p "$src"

tarball=$(mktemp)
trap 'rm -f "$tarball"' EXIT
curl -fsSL -o "$tarball" "$url"
echo "$sha256  $tarball" | sha256sum --check --quiet

tar -xjf "$tarball" -C "$src" --strip-components=1
patch -d "$src" -p1 <"$repo/opam/iter-1.9-oxcaml.patch"
opam pin add --yes --no-action iter.1.9 "$src"
