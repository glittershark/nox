open! Core

(* Show paths relative to the current directory, so that they're the same on every machine *)
let display_path path =
  let path = File_path.Absolute.to_string path in
  let cwd = Core_unix.getcwd () ^ "/" in
  Option.value (String.chop_prefix path ~prefix:cwd) ~default:path
;;

(* Run [f], and if it raises [Nox.Diagnostic.Error], print the diagnostic as the CLI would
   (without colour), with [source] as the source code of locations outside of any file,
   before re-raising it *)
let around ~source f =
  try f () with
  | Nox.Diagnostic.Error diagnostic as exn ->
    print_endline (Nox.Report.to_string ~string_source:source ~display_path diagnostic);
    raise exn
;;
