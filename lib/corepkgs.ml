open! Core
open! Import

let directory = File_path.Absolute.of_string "/__corepkgs__"

let path name =
  File_path.Absolute.append
    directory
    ((File_path.Relative.of_string [@alloc stack]) name) [@nontail]
;;

let contents path =
  if (File_path.Absolute.equal [@mode local])
       ((File_path.Absolute.dirname_defaulting_to_root [@alloc stack]) path)
       directory
  then (
    let name =
      (File_path.Part.to_string [@alloc stack])
        ((File_path.Absolute.basename_defaulting_to_dot [@alloc stack]) path)
    in
    let rec find = function
      | [] -> Null
      | (file, contents) :: rest ->
        if (String.equal [@mode local]) file name then This contents else find rest
    in
    find Corepkgs_files.by_filename [@nontail])
  else Null
;;
