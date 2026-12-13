open! Core
open! Import

(* What's known about a store path that was added *)
module Added = struct
  type t =
    { references : string iarray
    ; output_hashes : (string * string) iarray or_null
    (** For a derivation, its {!Derivation.hash_modulo} in base 16, by output *)
    }
end

type t =
  { added_paths : (File_path.Absolute.t, string) Portable_lockfree_htbl.t
  (** The store path of each path added, so that each is only hashed once *)
  ; added : (string, Added.t) Portable_lockfree_htbl.t
  (** Everything added, by store path. A read-only store doesn't write anything, so this
      is the only record of what was added. *)
  }

let read_only () =
  { added_paths =
      Portable_lockfree_htbl.create ~shrinking_allowed:false (module File_path.Absolute)
  ; added = Portable_lockfree_htbl.create ~shrinking_allowed:false (module String)
  }
;;

let record t path added =
  (* Adding the same path again gives the same information *)
  ignore (Portable_lockfree_htbl.add t.added ~key:path ~data:added : Added.t or_null)
;;

let find_added t ~loc path =
  match Portable_lockfree_htbl.find t.added path with
  | This added -> added
  | Null -> Diagnostic.raise ~loc [%string "path '%{path}' is not valid"]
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
    record t store_path { references = [::]; output_hashes = Null };
    (match Portable_lockfree_htbl.add t.added_paths ~key:path ~data:store_path with
     | Null -> store_path
     | This store_path -> store_path)
;;

let add_text t ~loc ~name ~contents ~references =
  let path = Store_path.make_text ~name ~contents ~references |> check_name ~loc ~name in
  record t path { references; output_hashes = Null };
  path
;;

let derivation_hashes t ~loc drv_path =
  match (find_added t ~loc drv_path).output_hashes with
  | This hashes -> hashes
  | Null -> Diagnostic.raise ~loc [%string "path '%{drv_path}' is not a derivation"]
;;

let add_derivation t ~loc (drv : Derivation.t) =
  let name = drv.name ^ ".drv" in
  let references = Derivation.references drv in
  let path =
    Store_path.make_text ~name ~contents:(Derivation.to_aterm drv) ~references
    |> check_name ~loc ~name
  in
  (* Computed now, since in read-only mode the derivation can't be read back to compute it
     when another derivation depends on it *)
  let output_hashes =
    Derivation.hash_modulo drv ~loc ~mask_outputs:false ~input_hashes:(fun drv_path ->
      derivation_hashes t ~loc drv_path)
    |> Iarray.map ~f:(fun (output, hash) -> output, Nix_hash.to_string hash Base16)
  in
  record t path { references; output_hashes = This output_hashes };
  path
;;

let closure t ~loc path =
  let rec visit seen path =
    if Set.mem seen path
    then seen
    else
      Iarray.fold (find_added t ~loc path).references ~init:(Set.add seen path) ~f:visit
  in
  visit
    (Portability_hacks.magic_uncontended__promise_deeply_immutable String.Set.empty)
    path
  |> Set.to_list
;;
