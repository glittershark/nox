open! Core

module Label = struct
  type t =
    { loc : Location.t
    ; message : string
    }
  [@@deriving sexp_of]
end

type t =
  { message : string
  ; loc : Location.t
  ; labels : Label.t list
  ; notes : string list
  }
[@@deriving sexp_of]

let create ?(labels = []) ?(notes = []) ~loc message = { message; loc; labels; notes }

let to_string_compact { message; loc; labels = _; notes = _ } =
  if Location.is_none loc
  then message
  else (
    let line, column = Location.start_line_and_column loc in
    let file =
      match loc.file with
      | Null -> ""
      | This file -> File_path.Absolute.to_string file ^ ":"
    in
    [%string "%{file}%{line#Int}:%{column#Int}: %{message}"])
;;

exception Error of t

let () =
  Sexplib0.Sexp_conv.Exn_converter.add [%extension_constructor Error] (function
    | Error t -> Sexp.List [ Atom "Nox.Diagnostic.Error"; Atom (to_string_compact t) ]
    | _ -> assert false)
;;

let raise ?labels ?notes ~loc message =
  Stdlib.raise (Error (create ?labels ?notes ~loc message))
;;

let quote s =
  let escaped =
    String.concat_map s ~f:(function
      | '\n' -> "\\n"
      | '\r' -> "\\r"
      | '\t' -> "\\t"
      | c -> String.of_char c)
  in
  [%string "'%{escaped}'"]
;;

let add_note t note = { t with notes = t.notes @ [ note ] }
