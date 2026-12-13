@@ portable

open! Core

(** The Nix store, as evaluation sees it. Everything that evaluation adds to the store
    goes through here, so whether and how things are added is decided in one place.

    There's one kind of store so far, {!read_only}. Adding to a real store will be done by
    talking to a nix daemon. *)

type t : value mod contended portable

(** A store that works out the store path of everything added to it, without adding
    anything, as Nix does in read-only mode, which is the default for
    [nix-instantiate --eval] *)
val read_only : unit -> t

(** Nix's [EvalState::copyPathToStore]: add the file, directory or symlink at [path],
    serialised as a NAR, and return its store path, which is named after [path]'s last
    component. Symlinks are added as symlinks, not followed.

    Each path is added once: adding it again returns the same store path, even if the file
    has changed since.

    Raises a diagnostic at [loc] if [path] doesn't exist or can't be read, or its name
    isn't valid in a store path. *)
val add_path : t -> loc:Location.t -> File_path.Absolute.t -> string

(** Nix's [Store::addTextToStore]: add a file named [name] containing [contents], which
    refers to the store paths in [references], sorted, without duplicates, and return its
    store path.

    Raises a diagnostic at [loc] if [name] isn't valid in a store path. *)
val add_text
  :  t
  -> loc:Location.t
  -> name:string
  -> contents:string
  -> references:string iarray
  -> string
