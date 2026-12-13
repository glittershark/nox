@@ portable

open! Core

(** Nix's built-in files, which [<nix/...>] finds when no search path entry has them. So
    far that's [fetchurl.nix], which nixpkgs' bootstrap imports. They're embedded from
    lib/corepkgs, which has Nix 2.34.9's copies as its binary embeds them: they start with
    a newline that src/libexpr/fetchurl.nix doesn't have, which shifts line numbers.

    They're at paths under {!directory}, a directory that doesn't exist, and only [import]
    reads them. Nix keeps them in a separate in-memory filesystem, where [readFile],
    [pathExists] and copying to the store work too, and its paths show as [/fetchurl.nix]
    as strings. *)

(** [/__corepkgs__] *)
val directory : File_path.Absolute.t

(** The path that [<nix/name>] finds, under {!directory} *)
val path : string @ local -> File_path.Absolute.t

(** The contents of the built-in file at [path], or [Null] if it isn't one *)
val contents : File_path.Absolute.t @ local -> string or_null
