switch_name := "5.4.0+ox"

promote:
  dune build @install @runtest || true
  dune promote || true
  dune fmt

# Running this again installs whatever's missing, so it also updates an existing switch.
# These are the same steps as "Install dependencies" in .github/workflows/ci.yml.
#
# Create the opam switch that .envrc uses, with nox's dependencies installed
switch:
  #!/usr/bin/env bash
  set -euo pipefail
  export OPAMSWITCH={{switch_name}} OPAMYES=1
  if ! opam switch list --short | grep -qxF "$OPAMSWITCH"; then
    opam switch create "$OPAMSWITCH" ocaml-variants.5.4.0+ox \
      --repos ox=git+https://github.com/oxcaml/opam-repository.git,default
  fi
  opam install --deps-only ox
  # Compiling ox peaks at ~14GB for a single process, so build it on its own
  OPAMJOBS=1 opam install ox
  # iter (which grace depends on) needs a patch to build under OxCaml. An existing pin,
  # such as one to a local checkout, is left alone.
  if ! opam pin list --short | grep -qx iter; then
    scripts/pin-iter.sh
  fi
  opam install . --deps-only --with-test
