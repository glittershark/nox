builtins.partition keeps the elements of each list in their original order, even when
the predicate takes longer for some elements than others, so that they finish out of
order when it's applied to them in parallel:

  $ cat > partition.nix <<'END'
  > let
  >   list = builtins.genList (x: x) 4000;
  >   slow = x: builtins.length (builtins.genList (y: y) (if builtins.div x 7 * 7 == x then 3000 else 1)) >= 0;
  >   even = x: builtins.div x 2 * 2 == x;
  >   p = builtins.partition (x: slow x && even x) list;
  > in
  > p.right == builtins.filter even list && p.wrong == builtins.filter (x: !even x) list
  > END
  $ nox eval -f partition.nix
  true
