open! Core
open! Import

(* What's known about a store path that was added *)
module Added = struct
  type t =
    { references : Store_path.t iarray
    ; output_hashes : (string * string) iarray or_null
    (** For a derivation, its {!Derivation.hash_modulo} in base 16, by output *)
    }
end

(* A path that was added without a filter, and how *)
module Added_path = struct
  type t =
    { path : File_path.Absolute.t
    ; name : string
    ; method_ : Derivation.Method.t
    }
  [@@deriving compare, equal, hash, sexp_of]
end

(* Something to fetch, with a constructor for each kind of thing that's fetched *)
module Fetch = struct
  type t =
    | Tarball of
        { name : string
        ; url : string
        ; hash : Nix_hash.t or_null
        } (** The arguments to [fetchTarball] *)
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  { added_paths : (Added_path.t, Store_path.t) Portable_lockfree_htbl.t
  (** The store path of each path added, so that each is only hashed once *)
  ; added : (Store_path.t, Added.t) Portable_lockfree_htbl.t
  (** Everything added, by store path. A read-only store doesn't write anything, so this
      is the only record of what was added. *)
  ; fetched : (Fetch.t, Store_path.t Parallel.Lazy.t) Portable_lockfree_htbl.t
  (** The store path of everything fetched, so that each thing is only fetched once, even
      when two domains ask for it at once *)
  }

let read_only () =
  { added_paths =
      Portable_lockfree_htbl.create ~shrinking_allowed:false (module Added_path)
  ; added = Portable_lockfree_htbl.create ~shrinking_allowed:false (module Store_path)
  ; fetched = Portable_lockfree_htbl.create ~shrinking_allowed:false (module Fetch)
  }
;;

let record t path added =
  (* Adding the same path again gives the same information *)
  ignore (Portable_lockfree_htbl.add t.added ~key:path ~data:added : Added.t or_null)
;;

let find_added t ~loc path =
  match Portable_lockfree_htbl.find t.added path with
  | This added -> added
  | Null -> Diagnostic.raise ~loc [%string "path '%{path#Store_path}' is not valid"]
;;

let exists path =
  match Core_unix.lstat (Store_path.to_string path) with
  | (_ : Core_unix.stats) -> true
  | exception Core_unix.Unix_error _ -> false
;;

(* The store path of [path] as [name], which is a fixed-output path without references,
   whose hash is of the path's NAR, or of the file's contents if [method_] is [Flat] *)
let compute_path_store_path ~loc ~name ~(method_ : Derivation.Method.t) ~filter path =
  let path_string = File_path.Absolute.to_string path in
  let stats =
    match Core_unix.lstat path_string with
    | stats -> stats
    | exception Core_unix.Unix_error ((ENOENT | ENOTDIR), _, _) ->
      Diagnostic.raise
        ~loc
        [%string "path %{Diagnostic.quote path_string} does not exist"]
    | exception Core_unix.Unix_error (error, _, _) ->
      Diagnostic.raise
        ~loc
        [%string
          "getting status of %{Diagnostic.quote path_string}: %{Core_unix.Error.message \
           error}"]
  in
  let hash =
    match method_ with
    | Nar ->
      let hasher = Nix_hash.Incremental.create Sha256 in
      Nar.dump path ~loc ~filter ~write:(fun s ~pos ~len ->
        Nix_hash.Incremental.add_substring hasher s ~pos ~len);
      Nix_hash.Incremental.finish hasher
    | Flat ->
      (match stats.st_kind with
       | S_REG -> ()
       | _ ->
         Diagnostic.raise
           ~loc
           [%string "file %{Diagnostic.quote path_string} is not a regular file"]);
      (* TODO: Hash the file in pieces, as [Nar.dump] does, rather than reading all of it *)
      Nix_hash.digest_string Sha256 (Filesystem.read_file ~loc path)
      |> [%globalize: Nix_hash.t]
  in
  Derivation.fixed_output_path ~loc ~name method_ hash
;;

let add_path_with t ~loc ~name ~method_ ~(filter @ local) ~(hash @ local) path =
  let compute () =
    let store_path = compute_path_store_path ~loc ~name ~method_ ~filter path in
    (* TODO: Nix gives a path that's in the store the references of its store path *)
    record t store_path { references = [::]; output_hashes = Null };
    store_path
  in
  let add () =
    match filter with
    (* What a filter leaves out isn't known without calling it *)
    | This _ -> compute ()
    | Null ->
      let key : Added_path.t = { path; name; method_ } in
      (match Portable_lockfree_htbl.find t.added_paths key with
       | This store_path -> store_path
       | Null ->
         (* Two domains adding the same path at once both hash it, which gives the same
            store path *)
         let store_path = compute () in
         (match Portable_lockfree_htbl.add t.added_paths ~key ~data:store_path with
          | Null -> store_path
          | This store_path -> store_path))
  in
  match hash with
  | Null -> add () [@nontail]
  | This hash ->
    let expected =
      Derivation.fixed_output_path ~loc ~name method_ ([%globalize: Nix_hash.t] hash)
    in
    (* TODO: Nix checks that the path is valid, which is that the store's database has it,
       not only that it exists *)
    if exists expected
    then (
      record t expected { references = [::]; output_hashes = Null };
      expected)
    else (
      let store_path = add () in
      if not (Store_path.equal store_path expected)
      then
        Diagnostic.raise
          ~loc
          [%string
            "store path mismatch in (possibly filtered) path added from \
             %{Diagnostic.quote (File_path.Absolute.to_string path)}"];
      store_path)
;;

let add_path t ~loc path =
  let name =
    match File_path.Absolute.basename path with
    | Some part -> File_path.Part.to_string part
    | None -> ""
  in
  add_path_with t ~loc ~name ~method_:Nar ~filter:Null ~hash:Null path
;;

let add_text t ~loc ~name ~contents ~references =
  let path = Store_path.make_text ~loc ~name ~contents ~references in
  record t path { references; output_hashes = Null };
  path
;;

(* Run [nix-prefetch-url] with [args], and return what it prints. Raises a diagnostic at
   [loc] with the last line of what it writes to stderr, which is its error, if it fails. *)
let nix_prefetch_url ~loc ~url args =
  let prog = "nix-prefetch-url" in
  let fail reason =
    Diagnostic.raise ~loc [%string "cannot fetch %{Diagnostic.quote url}: %{reason}"]
  in
  (* stderr goes to a file, not a pipe, so that the process can't block writing to it
     while we're reading stdout *)
  let stderr_path = Filename_unix.temp_file "nox-fetch" ".stderr" in
  let stderr = Core_unix.openfile stderr_path ~mode:[ O_RDWR ] in
  Core_unix.unlink stderr_path;
  Exn.protect
    ~finally:(fun () -> Core_unix.close stderr)
    ~f:(fun () ->
      match
        Core_unix.create_process_with_fds
          ~prog
          ~args
          ~stdin:Generate
          ~stdout:Generate
          ~stderr:(Use_this stderr)
          ()
      with
      | exception Core_unix.Unix_error (error, _, _) ->
        fail [%string "cannot run %{prog}: %{Core_unix.Error.message error}"]
      | { pid; stdin; stdout; stderr = `Did_not_create_fd } ->
        Core_unix.close stdin;
        let output =
          let channel = Core_unix.in_channel_of_descr stdout in
          Exn.protect
            ~finally:(fun () -> In_channel.close channel)
            ~f:(fun () -> In_channel.input_all channel)
        in
        (match Core_unix.waitpid pid with
         | Ok () -> output
         | Error _ ->
           let (_ : int64) = Core_unix.lseek stderr 0L ~mode:SEEK_SET in
           let errors = In_channel.input_all (Core_unix.in_channel_of_descr stderr) in
           (match
              String.split_lines errors
              |> List.filter ~f:(fun line -> not (String.is_empty (String.strip line)))
              |> List.last
            with
            | Some line -> fail (String.chop_prefix_if_exists line ~prefix:"error: ")
            | None -> fail [%string "%{prog} failed"])))
;;

(* The store path of [fetch], which [f] fetches if it hasn't been fetched already *)
let fetch_once par t (fetch : Fetch.t) ~f =
  let lzy =
    match Portable_lockfree_htbl.find t.fetched fetch with
    | This lzy -> lzy
    | Null ->
      let lzy = Parallel.Lazy.from_fun f in
      (match Portable_lockfree_htbl.add t.fetched ~key:fetch ~data:lzy with
       | Null -> lzy
       | This lzy -> lzy)
  in
  Parallel.Lazy.force par lzy
;;

let fetch_tarball par t ~loc ~name ~url ~hash =
  (* With a hash, the store path is known without fetching: it's a fixed-output path with
     recursive (NAR) hashing *)
  let expected =
    match hash with
    | Null -> Null
    | This hash ->
      This (Derivation.fixed_output_path ~loc ~name Nar hash, Nix_hash.to_string hash Sri)
  in
  (* The algorithm of the hash that [nix-prefetch-url] prints *)
  let algorithm =
    match hash with
    | Null -> Nix_hash.Algorithm.Sha256
    | This hash -> Nix_hash.algorithm hash
  in
  fetch_once
    par
    t
    (Tarball { name; url; hash })
    ~f:(fun _par ->
      let path =
        match expected with
        (* TODO: Nix checks that the path is valid, which is true if store's database has
           it, not only if it exists *)
        | This (path, _) when exists path -> path
        | _ ->
          (* TODO: Fetch the tarball ourselves, and add it to the store by talking to the
             nix daemon. Without a hash, this downloads the tarball every time, where Nix
             keeps what it downloaded for [tarball-ttl] seconds. *)
          let output =
            nix_prefetch_url
              ~loc
              ~url
              [ "--unpack"
              ; "--print-path"
              ; "--type"
              ; Nix_hash.Algorithm.to_string algorithm
              ; "--name"
              ; name
              ; "--"
              ; url
              ]
          in
          let unexpected_output () =
            Diagnostic.raise
              ~loc
              [%string
                "cannot fetch %{Diagnostic.quote url}: unexpected output from \
                 nix-prefetch-url: %{Diagnostic.quote output}"]
          in
          (* The hash, then the store path. The hash is checked here, since
             [nix-prefetch-url]'s error for a hash that's wrong doesn't say what the hash
             is. *)
          (match String.split_lines output with
           | [ hash; path ] ->
             (match expected with
              | Null -> ()
              | This (_, specified) ->
                let got =
                  match Nix_hash.parse_exn ~loc hash ~algorithm:(This algorithm) with
                  | hash -> Nix_hash.to_string hash Sri
                  | exception Diagnostic.Error _ -> unexpected_output ()
                in
                if not (String.equal specified got)
                then
                  Diagnostic.raise
                    ~loc
                    ~notes:
                      [ [%string "specified: %{specified}"]; [%string "got: %{got}"] ]
                    [%string
                      "hash mismatch in file downloaded from %{Diagnostic.quote url}"]);
             (match Store_path.parse path with
              | This path -> path
              | Null -> unexpected_output ())
           | _ -> unexpected_output ())
      in
      record t path { references = [::]; output_hashes = Null };
      path)
;;

let derivation_hashes t ~loc drv_path =
  match (find_added t ~loc drv_path).output_hashes with
  | This hashes -> hashes
  | Null ->
    Diagnostic.raise ~loc [%string "path '%{drv_path#Store_path}' is not a derivation"]
;;

let add_derivation t ~loc (drv : Derivation.t) =
  let name = drv.name ^ ".drv" in
  let references = Derivation.references drv in
  let path =
    Store_path.make_text_of_hash
      ~loc
      ~name
      ~contents_hash:(Derivation.aterm_hash drv)
      ~references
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
  let rec visit ((seen, paths) as acc) path =
    if Set.mem seen (Store_path.to_string path)
    then acc
    else
      Iarray.fold
        (find_added t ~loc path).references
        ~init:(Set.add seen (Store_path.to_string path), path :: paths)
        ~f:visit
  in
  let _, paths =
    visit
      (Portability_hacks.magic_uncontended__promise_deeply_immutable String.Set.empty, [])
      path
  in
  List.sort paths ~compare:Store_path.compare
;;
