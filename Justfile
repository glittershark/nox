promote:
  dune build @install @runtest || true
  dune promote || true
  dune fmt
