@@ portable

open! Core

(** Nox's errors: parse errors and evaluation errors, with the locations in the source
    code that they're about.

    These are plain immutable data, so that they can be raised in one domain and re-raised
    in another, as [Parallel.fork_join2] and [Parallel.Lazy.force] do. They're only
    converted to grace diagnostics, which aren't portable, for display, by [Report]. *)

module Label : sig
  (** A secondary location related to an error, with a message saying how it's related *)
  type t =
    { loc : Location.t
    ; message : string
    }
  [@@deriving sexp_of]
end

type t =
  { message : string (** What went wrong. A single line. *)
  ; loc : Location.t
  (** Where it went wrong: the expression being evaluated (or the token being parsed) when
      the error happened. [Location.none] if there's no such place. *)
  ; labels : Label.t list (** Other relevant locations *)
  ; notes : string list
  (** Context such as "while calling the 'head' builtin", innermost first *)
  ; catchable : bool [@sexp.bool]
  (** Whether [builtins.tryEval] catches the error. Only [throw] and failed assertions are
      catchable; every other error ends evaluation. *)
  }
[@@deriving sexp_of]

(** The exception for all of nox's parse and evaluation errors. It prints as
    [to_string_compact]. *)
exception Error of t

(** [catchable] defaults to [false] *)
val create
  :  ?labels:Label.t list
  -> ?notes:string list
  -> ?catchable:bool
  -> loc:Location.t
  -> string
  -> t

(** [raise ~loc message] raises [Error] *)
val raise
  :  ?labels:Label.t list
  -> ?notes:string list
  -> ?catchable:bool
  -> loc:Location.t
  -> string
  -> 'a

(** [s] in single quotes, with newlines and tabs escaped, for names in messages, which are
    a single line *)
val quote : string -> string

(** Add a note to the end of [t]'s notes, for context outside of what's already there *)
val add_note : t -> string -> t

(** [raise_with_note t note] raises [Error] for [t] with [note] added, for re-raising an
    error with more context *)
val raise_with_note : t -> string -> 'a

(** A one-line description, like ["1:5: division by zero"], with the file name if the
    location is in a file. Doesn't need the source code. *)
val to_string_compact : t -> string
