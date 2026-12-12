switch_name := "5.4.0+ox"

promote:
  dune build @install @runtest || true
  dune promote || true
  dune fmt

# Run the benchmarks in bench/. Arguments go to the core_bench runner, e.g.
# `just bench -matching Union -quota 5`. The runner refuses to run without
# BENCHMARKS_RUNNER. Outside Jane Street it always thinks that libraries aren't inlined
# into each other, so it needs -run-without-cross-library-inlining, but they are in the
# release profile.
bench *args="-quota 2":
  BENCHMARKS_RUNNER=TRUE dune exec --profile release bench/main.exe -- \
    -run-without-cross-library-inlining {{args}}

# Running this again installs whatever's missing, so it also updates an existing switch.
# These are the same steps as "Install dependencies" in .github/workflows/ci.yml, plus the
# dev tools, which CI doesn't need.
#
# Create the opam switch that .envrc uses, with nox's dependencies installed
switch:
  #!/usr/bin/env bash
  set -euo pipefail
  # A stale local copy of the default repo might be missing packages that the OxCaml
  # compiler depends on (e.g. conf-rsync), so refresh the repos first. This has to run
  # before OPAMSWITCH is set, since opam refuses to run with it set to a missing switch.
  opam update --repositories
  # opam can't see the system packages that shell.nix provides, so its depext check would
  # fail even when they're there.
  export OPAMSWITCH={{switch_name}} OPAMYES=1 OPAMASSUMEDEPEXTS=1
  # opam's build sandbox doesn't mount /nix/store by default, which hides those packages
  # from builds too.
  if [ -d /nix/store ]; then
    export OPAM_USER_PATH_RO=/nix/store${OPAM_USER_PATH_RO:+:$OPAM_USER_PATH_RO}
  fi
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
  # Dev tools. The ox repo has OxCaml-aware versions of these, which take precedence.
  # ocamlformat is pinned to the version CI checks formatting with.
  opam install ocamlformat.0.29.0+ox merlin ocaml-lsp-server utop
