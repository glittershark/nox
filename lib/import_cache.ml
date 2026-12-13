open! Core
open! Import

let import_cache
  : (File_path.Absolute.t, Value.t Parallel.Lazy.t) Portable_lockfree_htbl.t
  =
  Portable_lockfree_htbl.create ~shrinking_allowed:false (module File_path.Absolute)
;;

let do_import par ~store path =
  let #(path, expr) =
    match Corepkgs.contents path with
    | This contents -> #(path, Parser.parse_string ~file:path contents)
    | Null ->
      let path =
        if Filesystem_core.is_directory_exn (File_path.of_absolute path)
        then File_path.Absolute.append_part path (File_path.Part.of_string "default.nix")
        else path
      in
      #(path, Parser.parse_file path)
  in
  let env =
    Env.create ~directory:(File_path.Absolute.dirname_defaulting_to_root path) ~store
    |> Builtins.add_to_env
  in
  Eval.eval par ~env expr
;;

(* Imported values are cached by path alone, and keep the store of the first import.
   There's one store per evaluation, so that's the same store. *)
let import : Parallel.t @ local -> store:Store.t -> File_path.Absolute.t -> Value.t =
  fun par ~store path ->
  let lzy =
    match Portable_lockfree_htbl.find import_cache path with
    | This lzy -> lzy
    | Null ->
      let lzy = Parallel.Lazy.from_fun (fun par -> do_import par ~store path) in
      (match Portable_lockfree_htbl.add import_cache ~key:path ~data:lzy with
       | Null -> lzy
       | This lzy -> lzy)
  in
  Parallel.Lazy.force par lzy
;;

let () = Builtins.Private.set_import import
