open! Core

(* A location is one integer, so that it takes no memory apart from the field that it's
   in: the global position of its start in the high bits, and its length in the low bits.
   Each source has its own range of global positions. *)
let length_bits = 28
let max_length = (1 lsl length_bits) - 1
let max_position = 1 lsl (62 - length_bits)

module Source = struct
  type t =
    { file : File_path.Absolute.t or_null
    ; base : int (** The global position of its first byte: see [Location.t] *)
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

  (* Every source, by [base], for finding the one that a location is in *)
  let all : t Int.Map.t Atomic.t = Atomic.make Int.Map.empty
  let next_base = Atomic.make 0

  let create ~file contents =
    (* The position after the last byte is in the source too, for the end of the file *)
    let len = String.length contents + 1 in
    let base = Atomic.fetch_and_add next_base len in
    if base + len > max_position
    then raise_s [%message "Location.Source.create: too much source code" (base : int)];
    let t =
      { file
      ; base
      ; line_starts = Portable_lazy.from_fun (fun () -> line_starts contents)
      }
    in
    Atomic.update all ~pure_f:(fun all -> Map.set all ~key:base ~data:t);
    t
  ;;

  let file t = t.file
  let first_position t = t.base

  let find_exn position =
    match Map.closest_key (Atomic.get all) `Less_or_equal_to position with
    | Some (_, t) -> t
    | None -> raise_s [%message "Location.Source.find_exn: no source" (position : int)]
  ;;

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

type t = int

let none = -1
let is_none t = t < 0
let position t = t lsr length_bits
let length t = t land max_length

let of_positions ~start ~end_ =
  if end_ < start
  then none
  else (start lsl length_bits) lor Int.min (end_ - start) max_length
;;

let create (source : Source.t) ~start ~end_ =
  of_positions ~start:(source.base + start) ~end_:(source.base + end_)
;;

let span t1 t2 =
  if is_none t1 || is_none t2
  then none
  else of_positions ~start:(position t1) ~end_:(position t2 + length t2)
;;

let same_start t1 t2 = position t1 = position t2
let file t = if is_none t then Null else (Source.find_exn (position t)).file

let start_and_end t =
  if is_none t
  then #(-1, -1)
  else (
    let start = position t - (Source.find_exn (position t)).base in
    #(start, start + length t))
;;

let start_line_and_column t =
  if is_none t
  then 1, 0
  else (
    let source = Source.find_exn (position t) in
    Source.line_and_column source (position t - source.base))
;;

let to_string t =
  if is_none t
  then "none"
  else (
    let source = Source.find_exn (position t) in
    let #(start, end_) = start_and_end t in
    let pos offset =
      let line, column = Source.line_and_column source offset in
      [%string "%{line#Int}:%{(column - 1)#Int}"]
    in
    let file =
      match source.file with
      | Null -> ""
      | This file -> File_path.Absolute.to_string file ^ ":"
    in
    [%string "%{file}%{pos start}-%{pos end_}"])
;;

let sexp_of_t t = Sexp.Atom (to_string t)
