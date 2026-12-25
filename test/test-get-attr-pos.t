builtins.unsafeGetAttrPos gives where an attribute is defined. This prints the line and
column of each attribute of a set, or null for those without a position:

  $ cat > positions.nix <<'EOF'
  > s: builtins.concatStringsSep " " (map (n:
  >   let p = builtins.unsafeGetAttrPos n s;
  >   in if p == null then "${n}:null" else "${n}:${toString p.line}:${toString p.column}"
  > ) (builtins.attrNames s))
  > EOF

  $ echo '{ a = 1; }' > file.nix
  $ nox eval -expr 'baseNameOf (builtins.unsafeGetAttrPos "a" (import ./file.nix)).file'
  "file.nix"

Attributes that don't exist, or aren't defined in a file, have no position:

  $ nox eval -expr 'builtins.unsafeGetAttrPos "b" (import ./file.nix)'
  null
  $ nox eval -expr 'builtins.unsafeGetAttrPos "a" { a = 1; }'
  null

Every attribute of a path is defined where the path starts, and an attribute with several
definitions is where the first one is:

  $ cat > literal.nix <<'EOF'
  > let
  >   k = "dyn";
  >   s = {
  >     z.b.c = 1;
  >     z.d = 2;
  >     "q" = 3;
  >     ${k} = 4;
  >     ${k + "n"}.z = 5;
  >     ${null} = 6;
  >     m = { x = 1; w = 1; };
  >     m.y = 2;
  >     m.${k} = 3;
  >     inherit k;
  >     inherit (builtins) add
  >       sub;
  >   };
  >   r = rec { a = 1;
  >     b = a; };
  > in map (import ./positions.nix) [ s s.z s.z.b s.dynn s.m r ]
  > EOF
  $ nox eval -file literal.nix
  [ "add:14:24 dyn:7:5 dynn:8:5 k:13:13 m:10:5 q:6:5 sub:15:7 z:4:5" "b:4:5 d:5:5" "c:4:5" "z:8:5" "dyn:12:5 w:10:18 x:10:11 y:11:5" "a:17:13 b:18:5" ]

Merging literals keeps where each attribute is defined:

  $ cat > merged.nix <<'EOF'
  > let
  >   s = {
  >     a = { x = { p = 1; }; };
  >     a.x.q = 2;
  >     a = { y = 3; };
  >   };
  > in map (import ./positions.nix) [ s s.a s.a.x ]
  > EOF
  $ nox eval -file merged.nix
  [ "a:3:5" "x:3:11 y:5:11" "p:3:17 q:4:5" ]

An attribute of a // b is where it's defined in b, if b has it, even if that has no
position:

  $ cat > update.nix <<'EOF'
  > let
  >   l = { x = 1; y = 1; };
  >   r = { y = 2;
  >         z = 2; };
  >   unknown = builtins.mapAttrs (_: v: v);
  > in map (import ./positions.nix) [
  >   (l // r)
  >   (l // { })
  >   ({ } // l)
  >   (l // removeAttrs r [ "y" ])
  >   (l // unknown r)
  >   (unknown l // r)
  >   (builtins.intersectAttrs l r)
  > ]
  > EOF
  $ nox eval -file update.nix
  [ "x:2:9 y:3:9 z:4:9" "x:2:9 y:2:16" "x:2:9 y:2:16" "x:2:9 y:2:16 z:4:9" "x:2:9 y:null z:null" "x:null y:3:9 z:4:9" "y:3:9" ]

That's still so after enough updates that the earlier ones are forgotten:

  $ cat > many-updates.nix <<'EOF'
  > let
  >   range = n: builtins.genList (i: i) n;
  >   positions = import ./positions.nix;
  >   kept = { kept = 1; hidden = 1; };
  > in [
  >   (positions (builtins.foldl' (acc: i: acc // {
  >     last = i; }) kept (range 1000)))
  >   (positions (builtins.foldl' (acc: i: acc // builtins.mapAttrs (_: v: v) {
  >     hidden = i; }) kept (range 1000)))
  >   (positions (builtins.foldl' (acc: i: {
  >     first = i; } // acc) kept (range 1000)))
  > ]
  > EOF
  $ nox eval -file many-updates.nix
  [ "hidden:4:22 kept:4:12 last:7:5" "hidden:null kept:4:12" "first:11:5 hidden:4:22 kept:4:12" ]

Builtins that make sets:

  $ cat > builtins.nix <<'EOF'
  > let
  >   drv = derivation {
  >     name = "n"; system = "s"; builder = "b";
  >     type = "overwritten"; };
  > in map (import ./positions.nix) [
  >   (builtins.functionArgs ({ a, b ? 1,
  >     c }: 1))
  >   (builtins.listToAttrs [
  >     { name = "a"; value = 1; }
  >     { name = "b";
  >       value = 1; }
  >     { name = "a";  value = 2; }
  >   ])
  >   (builtins.listToAttrs (map (name: { inherit name; value = 1; }) [ "a" "b" ]))
  >   (builtins.listToAttrs [
  >     { name = "a"; value = 1; }
  >     (builtins.mapAttrs (_: v: v) { name = "b"; value = 1; })
  >   ])
  >   (builtins.mapAttrs (_: v: v) { a = 1; })
  >   (builtins.fromJSON "{\"a\":1}")
  >   { inherit (drv) name; }
  >   (builtins.intersectAttrs { name = 1; type = 1; builder = 1; } drv.out)
  >   drv.drvAttrs
  > ]
  > EOF
  $ nox eval -file builtins.nix
  [ "a:6:29 b:6:32 c:7:5" "a:9:19 b:11:7" "a:14:53 b:14:53" "a:16:19 b:null" "a:null" "a:null" "name:21:19" "builder:3:31 name:3:5 type:null" "builder:3:31 name:3:5 system:3:17 type:4:5" ]
