  $ cat <<EOF > file.nix
  > { x, y }: x + y
  > EOF
  $ nox eval -f file.nix -arg x=4 -arg y=8
  12

  $ cat <<EOF > file.nix
  > { x, y, z ? 10 }: x + y + z
  > EOF
  $ nox eval -f file.nix -arg x=4 -arg y=8
  22
  $ nox eval -f file.nix -arg x=4 -arg y=8 -arg z=20
  32
