# derivationStrict with 24 independent, expensive attributes, which are coerced in
# parallel, each of which keeps only a few thousand values live.
#
# Compare all domains against one:
#   ./_build/default/bin/main.exe eval -file bench/parallel_derivation_small.nix
#   OCAMLRUNPARAM=d=1 ./_build/default/bin/main.exe eval -file bench/parallel_derivation_small.nix
let
  sum = l: builtins.foldl' (a: b: a + b) 0 l;
  work = n: toString (builtins.foldl' (a: _: a + sum (builtins.genList (x: x + n) 1000)) n (builtins.genList (x: x) 3000));
  attrs = builtins.listToAttrs (builtins.genList (i: { name = "a${toString i}"; value = work i; }) 16);
in (derivationStrict ({ name = "x"; builder = "/bin/sh"; system = "x"; args = builtins.genList work 8; } // attrs)).out
