#!/usr/bin/env bash
# Fail if there are any open CRs (eg `CR require-failed:`) in tracked files.
# CR-soons (`CR-soon foo:`) are deliberately not matched.
#
# Usage: scripts/check-crs.sh [REV]   (defaults to the working tree)
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"

pattern='CR [a-zA-Z_-]+:'
if git grep -nE "$pattern" "$@" -- . ':!scripts/check-crs.sh'; then
  echo
  echo "error: found open CRs (see above)" >&2
  exit 1
fi
echo "No open CRs."
