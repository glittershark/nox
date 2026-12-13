# derivationStrict with 24 independent, expensive attributes, which are coerced in
# parallel. Each task keeps a 3,000,000-element list live, so running them at once makes
# the live heap much bigger than evaluating them one at a time; see
# parallel_derivation_small.nix for a version with a small live heap.
#
# Compare all domains against one:
#   ./_build/default/bin/main.exe eval -file bench/parallel_derivation.nix
#   OCAMLRUNPARAM=d=1 ./_build/default/bin/main.exe eval -file bench/parallel_derivation.nix
let
  work = n: toString (builtins.foldl' (a: b: a + b) n (builtins.genList (x: x) 3000000));
  attrs = builtins.listToAttrs (builtins.genList (i: { name = "a${toString i}"; value = work i; }) 16);
in (derivationStrict ({ name = "x"; builder = "/bin/sh"; system = "x"; args = builtins.genList work 8; } // attrs)).out
