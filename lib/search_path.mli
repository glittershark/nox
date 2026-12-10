@@ portable

open! Core
open! Import

(** The search path that [<foo/bar>] paths are looked up in, by [builtins.findFile] *)

module Entry : sig
  (** A lookup of [<prefix/rest>] looks for [rest] in [path]. An empty prefix matches
      every lookup. [path] is a directory, possibly relative to the current directory, or
      a URL. *)
  type t =
    { prefix : string
    ; path : string
    }
  [@@deriving sexp_of]
end

(** The entries of a [$NIX_PATH]-style string: [:]-separated, each either [path] or
    [prefix=path]. A [:] that's part of a URL, as in [nixpkgs=https://...] or
    [channel:nixos-unstable], doesn't separate entries. *)
val parse : string -> Entry.t iarray

(** The entries in [$NIX_PATH], read when the program starts *)
val from_environment : Entry.t iarray

(** The entries in a search path value, as taken by [builtins.findFile]: a list of sets
    with a [path], which is coerced to a string, and an optional [prefix] string *)
val of_value
  :  Parallel.t @ local
  -> env:Env.t
  -> loc:Location.t
  -> Value.t
  -> Entry.t iarray

(** The value of a search path, as in [builtins.nixPath]. The inverse of [of_value]. *)
val to_value : Entry.t iarray -> Value.t

module Lookup_result : sig
  type t =
    | Found of File_path.Absolute.t
    (** The first entry that matched and contained the path, with symlinks resolved *)
    | Not_found
    | Url of Entry.t
    (** The first entry that matched was a URL, which isn't supported yet *)
  [@@deriving sexp_of]
end

(** Look up [path] (the [foo/bar] in [<foo/bar>]) in [entries], in order *)
val lookup : Entry.t iarray -> string -> Lookup_result.t
