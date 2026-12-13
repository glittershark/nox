open! Core
open! Import

type t =
  { added_paths : (File_path.Absolute.t, string) Portable_lockfree_htbl.t
  (** The store path of each path added, so that each is only hashed once *)
  }

let read_only () =
  { added_paths =
      Portable_lockfree_htbl.create ~shrinking_allowed:false (module File_path.Absolute)
  }
;;

let check_name ~loc ~name path =
  match Store_path.Name.error name with
  | Null -> path
  | This error ->
    Diagnostic.raise
      ~loc
      [%string "path '%{Store_path.base_name path}' is not a valid store path: %{error}"]
;;

(* The store path of [path] serialised as a NAR, which is a fixed-output path with
   recursive (NAR) hashing, SHA-256, and no references: Nix's [makeFixedOutputPath] *)
let compute_path_store_path ~loc path =
  (match Core_unix.lstat (File_path.Absolute.to_string path) with
   | (_ : Core_unix.stats) -> ()
   | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
     Diagnostic.raise
       ~loc
       [%string
         "path %{Diagnostic.quote (File_path.Absolute.to_string path)} does not exist"]
   | exception Core_unix.Unix_error (error, _, _) ->
     Diagnostic.raise
       ~loc
       [%string
         "getting status of %{Diagnostic.quote (File_path.Absolute.to_string path)}: \
          %{Core_unix.Error.message error}"]);
  let hasher = Nix_hash.Incremental.create Sha256 in
  Nar.dump path ~loc ~write:(fun s ~pos ~len ->
    Nix_hash.Incremental.add_substring hasher s ~pos ~len);
  let name =
    match File_path.Absolute.basename path with
    | Some part -> File_path.Part.to_string part
    | None -> ""
  in
  Store_path.make ~type_:"source" ~hash:(Nix_hash.Incremental.finish hasher) ~name
  |> check_name ~loc ~name
;;

let add_path t ~loc path =
  match Portable_lockfree_htbl.find t.added_paths path with
  | This store_path -> store_path
  | Null ->
    (* Two domains adding the same path at once both hash it, which gives the same store
       path *)
    let store_path = compute_path_store_path ~loc path in
    (match Portable_lockfree_htbl.add t.added_paths ~key:path ~data:store_path with
     | Null -> store_path
     | This store_path -> store_path)
;;

let add_text (_ : t) ~loc ~name ~contents ~references =
  Store_path.make_text ~name ~contents ~references |> check_name ~loc ~name
;;
