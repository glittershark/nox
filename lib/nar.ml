open! Core
open! Import

(* A NAR is a sequence of strings, each preceded by its length as a 64-bit little-endian
   integer, and padded with zeros to a multiple of 8 bytes *)
let zeros = String.make 8 '\000'

let write_length ~write len =
  let buf = (Bytes.create [@alloc stack]) 8 in
  for i = 0 to 7 do
    Bytes.unsafe_set buf i (Char.unsafe_of_int ((len lsr (8 * i)) land 0xff))
  done;
  write
    (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf)
    ~pos:0
    ~len:8 [@nontail]
;;

let write_padding ~write len =
  let partial = len land 7 in
  if partial <> 0 then write zeros ~pos:0 ~len:(8 - partial)
;;

let write_string ~write s =
  write_length ~write (String.length s);
  write s ~pos:0 ~len:(String.length s);
  write_padding ~write (String.length s)
;;

let unix_error ~loc ~what path (error : Core_unix.Error.t) =
  Diagnostic.raise
    ~loc
    [%string "%{what} %{Diagnostic.quote path}: %{Core_unix.Error.message error}"]
;;

(* The names in the directory at [path], sorted by byte, as Nix's directory entries are *)
let directory_entries ~loc path =
  match Core_unix.opendir path with
  | exception Core_unix.Unix_error (error, _, _) ->
    unix_error ~loc ~what:"opening directory" path error
  | handle ->
    let rec read names =
      match Core_unix.readdir_opt handle with
      | None -> names
      | Some ("." | "..") -> read names
      | Some name -> read (name :: names)
      | exception Core_unix.Unix_error (error, _, _) ->
        Core_unix.closedir handle;
        unix_error ~loc ~what:"reading directory" path error
    in
    let names = read [] in
    Core_unix.closedir handle;
    List.sort names ~compare:String.compare
;;

(* Write the [size] bytes of the file at [path], using [buf] *)
let write_contents ~loc ~write ~buf path ~size =
  let fd =
    try Core_unix.openfile path ~mode:[ O_RDONLY ] with
    | Core_unix.Unix_error (error, _, _) ->
      unix_error ~loc ~what:"opening file" path error
  in
  let rec copy remaining =
    if remaining > 0
    then (
      match Core_unix.read fd ~buf ~pos:0 ~len:(Int.min remaining (Bytes.length buf)) with
      | 0 ->
        Diagnostic.raise
          ~loc
          [%string "file %{Diagnostic.quote path} changed while reading it"]
      | n ->
        write
          (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf)
          ~pos:0
          ~len:n;
        copy (remaining - n)
      | exception Core_unix.Unix_error (error, _, _) ->
        unix_error ~loc ~what:"reading file" path error)
  in
  match copy size with
  | () -> Core_unix.close fd
  | exception exn ->
    Core_unix.close fd;
    raise exn
;;

let dump path ~loc ~filter ~write =
  (* Big enough for the largest file so far, up to 64 KiB. Most files are small, and a
     buffer that size would be allocated directly in the major heap. *)
  let buf = ref (Bytes.create 0) in
  let buf_for_size size =
    let len = Int.min size 65536 in
    if Bytes.length !buf < len then buf := Bytes.create len;
    !buf
  in
  let write_string s = write_string ~write s in
  let lstat path =
    try Core_unix.lstat path with
    | Core_unix.Unix_error (error, _, _) ->
      unix_error ~loc ~what:"getting status of" path error
  in
  let rec write_node path (stats : Core_unix.stats) =
    write_string "(";
    write_string "type";
    (match stats.st_kind with
     | S_REG ->
       write_string "regular";
       if stats.st_perm land 0o100 <> 0
       then (
         write_string "executable";
         write_string "");
       write_string "contents";
       let size = Int64.to_int_exn stats.st_size in
       write_length ~write size;
       write_contents ~loc ~write ~buf:(buf_for_size size) path ~size;
       write_padding ~write size
     | S_LNK ->
       write_string "symlink";
       write_string "target";
       let target =
         try Core_unix.readlink path with
         | Core_unix.Unix_error (error, _, _) ->
           unix_error ~loc ~what:"reading symlink" path error
       in
       write_string target
     | S_DIR ->
       write_string "directory";
       List.iter (directory_entries ~loc path) ~f:(fun name ->
         let path = path ^ "/" ^ name in
         let stats = lstat path in
         let is_included =
           match filter with
           | Null -> true
           | This filter ->
             filter #(path, Filesystem.Entry_kind.of_file_kind stats.st_kind)
         in
         if is_included
         then (
           write_string "entry";
           write_string "(";
           write_string "name";
           write_string name;
           write_string "node";
           write_node path stats;
           write_string ")"))
     | S_CHR | S_BLK | S_FIFO | S_SOCK ->
       Diagnostic.raise
         ~loc
         [%string "file %{Diagnostic.quote path} has an unsupported type"]);
    write_string ")"
  in
  write_string "nix-archive-1";
  let path = File_path.Absolute.to_string path in
  write_node path (lstat path) [@nontail]
;;
