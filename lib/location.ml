open! Core

type t =
  { file : File_path.Absolute.t or_null
  ; start : Lexing.position
  ; end_ : Lexing.position
  }

let none = { file = Null; start = Lexing.dummy_pos; end_ = Lexing.dummy_pos }

let of_positions ((start : Lexing.position), end_) =
  let file : File_path.Absolute.t or_null =
    if String.is_empty start.pos_fname
    then Null
    else
      (* Safe, because [pos_fname] comes from [File_path.Absolute.to_string] *)
      This (File_path.Absolute.Expert.unchecked_of_canonical_string start.pos_fname)
  in
  { file; start; end_ }
;;

let to_string { file; start; end_ } =
  let pos (p : Lexing.position) =
    [%string "%{p.pos_lnum#Int}:%{(p.pos_cnum - p.pos_bol)#Int}"]
  in
  let file =
    match file with
    | Null -> ""
    | This file -> File_path.Absolute.to_string file ^ ":"
  in
  [%string "%{file}%{pos start}-%{pos end_}"]
;;

let sexp_of_t t = Sexp.Atom (to_string t)
let span t1 t2 = { t1 with end_ = t2.end_ }
let is_none t = t.start.pos_cnum < 0 || t.end_.pos_cnum < t.start.pos_cnum

let start_line_and_column { start; _ } =
  start.pos_lnum, start.pos_cnum - start.pos_bol + 1
;;
