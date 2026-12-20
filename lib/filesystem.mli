@@ portable

open! Core

(** Reading the filesystem, for builtins that read files and directories *)

(** Nix's [SourcePath::resolveSymlinks]: [path] with every symlink in it replaced by its
    target, including the last component. [..] goes up from the directory containing it,
    without looking at the filesystem, and a component that doesn't exist is kept as it
    is, along with everything after it.

    Raises a diagnostic at [loc] if there are more than 1024 symlinks, which is taken to
    be a cycle, or a path can't be examined. *)
val resolve_symlinks : loc:Location.t -> File_path.Absolute.t -> File_path.Absolute.t

module Entry_kind : sig
  type t =
    | Regular
    | Directory
    | Symlink
    | Unknown (** Anything else, such as a FIFO or a device *)

  val of_file_kind : Core_unix.file_kind -> t

  (** As [builtins.readDir] names it: ["regular"], ["directory"], ["symlink"] or
      ["unknown"] *)
  val to_string : t -> string
end

(** The names and kinds of the entries in the directory at [path], which should have its
    symlinks resolved, in no particular order. Symlinks in it aren't followed.

    Raises a diagnostic at [loc] if [path] doesn't exist or can't be read as a directory. *)
val read_directory
  :  loc:Location.t
  -> File_path.Absolute.t
  -> (string * Entry_kind.t) list

(** The contents of the file at [path], which should have its symlinks resolved. Raises a
    diagnostic at [loc] if [path] doesn't exist or can't be read. *)
val read_file : loc:Location.t -> File_path.Absolute.t -> string
