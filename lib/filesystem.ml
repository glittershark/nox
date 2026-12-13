open! Core
open! Import

let max_symlinks = 1024

let getting_status_error ~loc path error =
  Diagnostic.raise
    ~loc
    [%string
      "getting status of %{Diagnostic.quote path}: %{Core_unix.Error.message error}"]
;;

(* The path of components [rev_components], which are in reverse *)
let of_rev_components rev_components =
  "/" ^ String.concat ~sep:"/" (List.rev rev_components)
;;

let resolve_symlinks ~loc path =
  let rec resolve rev_resolved todo ~symlinks =
    match todo with
    | [] -> File_path.Absolute.of_string (of_rev_components rev_resolved)
    | ("" | ".") :: todo -> resolve rev_resolved todo ~symlinks
    | ".." :: todo ->
      (match rev_resolved with
       | [] -> resolve [] todo ~symlinks
       | _ :: parent -> resolve parent todo ~symlinks)
    | component :: todo ->
      let rev_candidate = component :: rev_resolved in
      let candidate = of_rev_components rev_candidate in
      (match Core_unix.lstat candidate with
       | { st_kind = S_LNK; _ } ->
         if symlinks >= max_symlinks
         then
           Diagnostic.raise
             ~loc
             [%string
               "infinite symlink recursion in path %{Diagnostic.quote \
                (File_path.Absolute.to_string path)}"];
         let target = Core_unix.readlink candidate in
         (* The target is relative to the directory containing the symlink *)
         let rev_base =
           if String.is_prefix target ~prefix:"/" then [] else rev_resolved
         in
         resolve rev_base (String.split target ~on:'/' @ todo) ~symlinks:(symlinks + 1)
       | _ -> resolve rev_candidate todo ~symlinks
       | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
         resolve rev_candidate todo ~symlinks
       | exception Core_unix.Unix_error (error, _, _) ->
         getting_status_error ~loc candidate error)
  in
  resolve [] (String.split (File_path.Absolute.to_string path) ~on:'/') ~symlinks:0
;;

module Entry_kind = struct
  type t =
    | Regular
    | Directory
    | Symlink
    | Unknown

  let of_file_kind : Core_unix.file_kind -> t = function
    | S_REG -> Regular
    | S_DIR -> Directory
    | S_LNK -> Symlink
    | S_CHR | S_BLK | S_FIFO | S_SOCK -> Unknown
  ;;

  let to_string = function
    | Regular -> "regular"
    | Directory -> "directory"
    | Symlink -> "symlink"
    | Unknown -> "unknown"
  ;;
end

let read_directory ~loc path =
  let path = File_path.Absolute.to_string path in
  (match Core_unix.lstat path with
   | (_ : Core_unix.stats) -> ()
   | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
     Diagnostic.raise ~loc [%string "path %{Diagnostic.quote path} does not exist"]
   | exception Core_unix.Unix_error (error, _, _) -> getting_status_error ~loc path error);
  let cannot_read error =
    Diagnostic.raise
      ~loc
      [%string "cannot read directory \"%{path}\": %{Core_unix.Error.message error}"]
  in
  match Core_unix.opendir path with
  | exception Core_unix.Unix_error (error, _, _) -> cannot_read error
  | handle ->
    let rec read entries =
      match Core_unix.readdir_detailed_opt handle with
      | None -> entries
      | Some { name = "." | ".."; _ } -> read entries
      | Some { name; kind; inode = _ } ->
        (* Not every filesystem gives the kind *)
        let kind =
          match kind with
          | Some kind -> kind
          | None ->
            (match Core_unix.lstat (path ^/ name) with
             | { st_kind; _ } -> st_kind
             | exception Core_unix.Unix_error (error, _, _) ->
               Core_unix.closedir handle;
               getting_status_error ~loc (path ^/ name) error)
        in
        read ((name, Entry_kind.of_file_kind kind) :: entries)
      | exception Core_unix.Unix_error (error, _, _) ->
        Core_unix.closedir handle;
        cannot_read error
    in
    let entries = read [] in
    Core_unix.closedir handle;
    entries
;;

let read_file ~loc path =
  let path = File_path.Absolute.to_string path in
  (* Nix opens with [O_NOFOLLOW], which Unix doesn't have. [path]'s symlinks have been
     resolved, so this only differs if it's replaced by a symlink in between. *)
  let fd =
    match Core_unix.openfile path ~mode:[ O_RDONLY; O_CLOEXEC ] with
    | fd -> fd
    | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
      Diagnostic.raise ~loc [%string "path %{Diagnostic.quote path} does not exist"]
    | exception Core_unix.Unix_error (error, _, _) ->
      Diagnostic.raise
        ~loc
        [%string
          "opening file %{Diagnostic.quote path}: %{Core_unix.Error.message error}"]
  in
  Exn.protect
    ~finally:(fun () -> Core_unix.close fd)
    ~f:(fun () ->
      (* Exactly as many bytes as [fstat] gives, so a file whose size isn't known in
         advance, like those in /proc, is empty. Nix does this too. *)
      let size = (Core_unix.fstat fd).st_size |> Int64.to_int_exn in
      let buf = Bytes.create size in
      let rec read pos =
        if pos < size
        then (
          match Core_unix.read fd ~buf ~pos ~len:(size - pos) with
          | 0 ->
            Diagnostic.raise
              ~loc
              [%string "unexpected end-of-file reading %{Diagnostic.quote path}"]
          | n -> read (pos + n)
          | exception Core_unix.Unix_error (error, _, _) ->
            Diagnostic.raise
              ~loc
              [%string
                "read of %{(size - pos)#Int} bytes: %{Core_unix.Error.message error}"])
      in
      read 0;
      Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf) [@nontail]
;;
