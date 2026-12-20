@@ portable

open! Core

(** Nix archives (NARs): the serialisation of a file, symlink or directory tree that Nix
    hashes, and copies to the store, when adding a path to the store *)

(** Write the NAR of the file, symlink or directory at [path] to [write], in pieces, as
    Nix's [dumpPath] does. Symlinks are written as symlinks, not followed. [write] mustn't
    keep the string it's given, which can change after it returns.

    If [filter] returns [false] for a file under [path], that file is skipped.

    Raises a diagnostic at [loc] if something in the tree isn't a regular file, symlink or
    directory, or can't be read. *)
val dump
  :  File_path.Absolute.t
  -> loc:Location.t
  -> filter:(#(string * Filesystem.Entry_kind.t) -> bool) or_null @ local
  -> write:(string @ local -> pos:int -> len:int -> unit) @ local
  -> unit
