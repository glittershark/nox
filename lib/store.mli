@@ portable

open! Core

(** The Nix store, as evaluation sees it. Everything that evaluation adds to the store
    goes through here, so whether and how things are added is decided in one place.

    There's one kind of store so far, {!read_only}. Adding to a real store will be done by
    talking to a nix daemon. Until then, {!fetch_tarball} is the one thing that adds to
    the real store, by running [nix-prefetch-url]. *)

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
val add_path : t -> loc:Location.t -> File_path.Absolute.t -> Store_path.t

(** Nix's [addPath], exposed as [builtins.path]. This is like [add_path], but the store
    path is named [name], and:

    - If [method_] is [Flat], [path] must be a regular file, and its contents are hashed
      instead of its NAR.
    - If [filter] returns [false] for a file under [path], that file is skipped.
    - If [hash] is given and its store path already exists, [path] isn't read. Otherwise,
      it's an error if [path]'s hash isn't [hash].

    Raises a diagnostic at [loc] as [add_path] does. *)
val add_path_with
  :  t
  -> loc:Location.t
  -> name:string
  -> method_:Derivation.Method.t
  -> filter:(#(string * Filesystem.Entry_kind.t) -> bool) or_null @ local
  -> hash:Nix_hash.t or_null @ local
  -> File_path.Absolute.t
  -> Store_path.t

(** The fetching part of [builtins.fetchTarball]: download the tarball at [url], unpack
    it, add what's in it to the real store as [name], and return its store path. If
    everything in the tarball is in one directory, that directory's contents are added,
    without the directory. This is done even by a read-only store, since what's fetched
    has to be there to be read.

    If [hash] is given and its store path already exists, nothing is fetched. Otherwise,
    it's an error if the unpacked tarball's NAR hash isn't [hash].

    Each tarball is fetched once: fetching it again returns the same store path.

    Raises a diagnostic at [loc] if the tarball can't be fetched or unpacked, or [name]
    isn't valid in a store path. *)
val fetch_tarball
  :  Parallel.t @ local
  -> t
  -> loc:Location.t
  -> name:string
  -> url:string
  -> hash:Nix_hash.t or_null
  -> Store_path.t

(** The store path of a tree fetched by [builtins.fetchTree] whose NAR hash is [nar_hash].
    Nothing is fetched, so the path might not exist. *)
val tree_path : t -> loc:Location.t -> nar_hash:Nix_hash.t -> Store_path.t

(** Nix's [writeDerivation]: add a derivation, and return its store path, which is named
    after the derivation with [.drv] appended. *)
val add_derivation : t -> loc:Location.t -> Derivation.t -> Store_path.t

(** Nix's [pathDerivationModulo]: the {!Derivation.hash_modulo} of each output of the
    derivation at [drv_path], in base 16, sorted by output, for computing the paths of
    derivations that depend on it. Raises a diagnostic at [loc] if [drv_path] isn't a
    derivation that was added. *)
val derivation_hashes : t -> loc:Location.t -> Store_path.t -> (string * string) iarray

(** Nix's [computeFSClosure]: [path] and everything it refers to, directly or indirectly,
    sorted. Raises a diagnostic at [loc] if any of them wasn't added. *)
val closure : t -> loc:Location.t -> Store_path.t -> Store_path.t list

(** Nix's [Store::addTextToStore]: add a file named [name] containing [contents], which
    refers to the store paths in [references], sorted, without duplicates, and return its
    store path.

    Raises a diagnostic at [loc] if [name] isn't valid in a store path. *)
val add_text
  :  t
  -> loc:Location.t
  -> name:string
  -> contents:string
  -> references:Store_path.t iarray
  -> Store_path.t
