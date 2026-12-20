open! Core

module Source = struct
  type t =
    { file : File_path.Absolute.t or_null
    ; line_starts : int iarray Portable_lazy.t (** The offset of the start of each line *)
    }

  let line_starts contents =
    let len = String.length contents in
    let n_lines =
      let mutable n = 1 in
      for i = 0 to len - 1 do
        match contents.[i] with
        | '\n' -> n <- n + 1
        | '\r' when i + 1 >= len || not (Char.equal contents.[i + 1] '\n') -> n <- n + 1
        | _ -> ()
      done;
      n
    in
    let line_starts = Array.create ~len:n_lines 0 in
    let mutable line = 1 in
    for i = 0 to len - 1 do
      match contents.[i] with
      | '\n' ->
        line_starts.(line) <- i + 1;
        line <- line + 1
      | '\r' when i + 1 >= len || not (Char.equal contents.[i + 1] '\n') ->
        line_starts.(line) <- i + 1;
        line <- line + 1
      | _ -> ()
    done;
    Iarray.unsafe_of_array__promise_no_mutation line_starts
  ;;

  let create ~file contents =
    { file; line_starts = Portable_lazy.from_fun (fun () -> line_starts contents) }
  ;;

  let file t = t.file
  let none = { file = Null; line_starts = Portable_lazy.from_val [: 0 :] }

  (* The 1-based line and column of [offset] *)
  let line_and_column t offset =
    let line_starts = Portable_lazy.force t.line_starts in
    (* The last line that starts at or before [offset] *)
    let rec search lo hi =
      if hi - lo <= 1
      then lo
      else (
        let mid = (lo + hi) / 2 in
        if Iarray.get line_starts mid <= offset then search mid hi else search lo mid)
    in
    let line = search 0 (Iarray.length line_starts) in
    line + 1, offset - Iarray.get line_starts line + 1
  ;;
end

type t =
  { source : Source.t
  ; start : int
  ; end_ : int
  }

let none = { source = Source.none; start = -1; end_ = -1 }
let file t = t.source.file

let to_string { source; start; end_ } =
  let pos offset =
    let line, column = Source.line_and_column source offset in
    [%string "%{line#Int}:%{(column - 1)#Int}"]
  in
  let file =
    match source.file with
    | Null -> ""
    | This file -> File_path.Absolute.to_string file ^ ":"
  in
  [%string "%{file}%{pos start}-%{pos end_}"]
;;

let sexp_of_t t = Sexp.Atom (to_string t)
let span t1 t2 = { t1 with end_ = t2.end_ }
let is_none t = t.start < 0 || t.end_ < t.start
let start_line_and_column t = Source.line_and_column t.source t.start
