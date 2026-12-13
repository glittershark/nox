switch_name := "5.4.0+ox"

promote:
  dune build @install @runtest || true
  dune promote || true
  dune fmt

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
  # --with-dev-setup installs ocamlformat, at the version dune-project pins.
  opam install . --deps-only --with-test --with-dev-setup
  # Dev tools. The ox repo has OxCaml-aware versions of these, which take precedence.
  opam install merlin ocaml-lsp-server utop

# Install memtrace_viewer, for looking at traces written with MEMTRACE=file.ctf. It's kept
# out of `just switch` because it pulls in a large web stack (async, bonsai, js_of_ocaml).
memtrace-viewer:
  #!/usr/bin/env bash
  set -euo pipefail
  export OPAMSWITCH={{switch_name}} OPAMYES=1 OPAMASSUMEDEPEXTS=1
  if [ -d /nix/store ]; then
    export OPAM_USER_PATH_RO=/nix/store${OPAM_USER_PATH_RO:+:$OPAM_USER_PATH_RO}
  fi
  # incremental needs a patch to build in opam's sandbox on NixOS. An existing pin is
  # left alone.
  if ! opam pin list --short | grep -qx incremental; then
    scripts/pin-incremental.sh
  fi
  opam install memtrace_viewer
