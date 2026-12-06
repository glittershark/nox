open! Core
open! Import

let import_cache
  : (File_path.Absolute.t, Value.t Parallel.Lazy.t) Portable_lockfree_htbl.t
  =
  Portable_lockfree_htbl.create ~shrinking_allowed:false (module File_path.Absolute)
;;

let do_import par path =
  let env =
    Env.create ~directory:(File_path.Absolute.dirname_defaulting_to_root path)
    |> Builtins.add_to_env
  in
  Parser.parse_file (File_path.Absolute.to_string path) |> Eval.eval par ~env
;;

let import par path =
  let lzy =
    match Portable_lockfree_htbl.find import_cache path with
    | This lzy -> lzy
    | Null ->
      let lzy = Parallel.Lazy.from_fun (fun par -> do_import par path) in
      (match Portable_lockfree_htbl.add import_cache ~key:path ~data:lzy with
       | Null -> lzy
       | This lzy -> lzy)
  in
  Parallel.Lazy.force par lzy
;;

let () = Builtins.Private.set_import import
