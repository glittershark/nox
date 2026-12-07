open! Core

(** Display [Diagnostic.t]s, by converting them to grace diagnostics and rendering those
    with grace's ANSI renderer.

    Grace's types (which contain closures) and its renderer (which uses global state)
    aren't portable, so this module isn't: it's only used at the edges, once an error has
    been raised and caught, like in the CLI and in tests.

    Every function takes the same optional arguments, which say where to find the source
    code that locations refer to:

    - [string_source] is the source code for locations that aren't in a file, like the
      expression passed to [nox eval -expr]. If it isn't given, those locations are shown
      as positions in a note, without the code.
    - [display_path] says how to show the path of a file. It defaults to the absolute
      path. Files are read when the diagnostic is converted, and positions in files which
      can't be read are shown in notes, like locations without [string_source]. *)

type 'a with_sources :=
  ?string_source:string -> ?display_path:(File_path.Absolute.t -> string) -> 'a

(** The name shown for locations in [string_source] *)
val string_source_name : string

val to_grace : (Diagnostic.t -> unit Grace.Diagnostic.t) with_sources

(** Render a diagnostic in full, with snippets of source code. [color] (default [false])
    controls whether it's styled with ANSI escape codes. Ends without a newline. *)
val to_string : (?color:bool -> Diagnostic.t -> string) with_sources

(** Render a diagnostic on one line, like ["«string»:1:3: error: division by zero"] *)
val to_string_compact : (Diagnostic.t -> string) with_sources
