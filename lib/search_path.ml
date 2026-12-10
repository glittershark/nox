open! Core
open! Import

module Entry = struct
  type t =
    { prefix : string
    ; path : string
    }
  [@@deriving sexp_of]

  let of_string s =
    match String.lsplit2 s ~on:'=' with
    | None -> { prefix = ""; path = s }
    | Some (prefix, path) -> { prefix; path }
  ;;
end

(* A port of [EvalSettings::isPseudoUrl] from nix's libexpr/eval-settings.cc, plus
   [flake:], which nix also fetches *)
let is_url s =
  String.is_prefix s ~prefix:"channel:"
  || String.is_prefix s ~prefix:"flake:"
  ||
  match String.substr_index s ~pattern:"://" with
  | None -> false
  | Some i ->
    List.mem
      [ "http"; "https"; "file"; "channel"; "git"; "s3"; "ssh" ]
      (String.prefix s i)
      ~equal:String.equal
;;

(* A port of [EvalSettings::parseNixPath] from nix's libexpr/eval-settings.cc *)
let parse s =
  let n = String.length s in
  let rec loop start acc =
    if start >= n
    then List.rev acc
    else (
      (* Find the end of the entry, and where its path starts *)
      let rec scan p path_start =
        if p < n && Char.( <> ) s.[p] ':'
        then scan (p + 1) (if Char.equal s.[p] '=' then p + 1 else path_start)
        else p, path_start
      in
      let stop, path_start = scan start start in
      (* A [:] in a URL is part of the entry *)
      let stop =
        if stop < n && is_url (String.drop_prefix s path_start)
        then (
          match String.index_from s (stop + 1) ':' with
          | Some i -> i
          | None -> n)
        else stop
      in
      let acc = String.sub s ~pos:start ~len:(stop - start) :: acc in
      loop (stop + 1) acc)
  in
  loop 0 []
  |> List.filter_map ~f:(fun s ->
    if String.is_empty s then None else Some (Entry.of_string s))
  |> Iarray.of_list
;;

(* TODO: When [$NIX_PATH] isn't set, the search path comes from the [nix-path] setting in
   nix.conf, which isn't read *)
let from_environment =
  match Sys.getenv "NIX_PATH" with
  | None -> [::]
  | Some s -> parse s
;;

let of_value par ~env ~loc value =
  Value.to_list_exn par ~loc value
  |> Parallel.Arrays.Iarray.of_iarray
  |> Parallel.Arrays.Iarray.map par ~f:(fun par entry ->
    let { Value.Attrs.attrs } = Value.to_attrs_exn par ~loc entry in
    let path =
      let ident = Ident.of_string "path" in
      match Map.find_or_null attrs ident with
      | Null -> Eval.raise_attribute_missing ~loc ident
      | This path ->
        Eval.coerce_to_string
          par
          ~env
          ~loc
          ~kind:{ strong = false; import_paths = false }
          path
    in
    let prefix =
      match Map.find_or_null attrs (Ident.of_string "prefix") with
      | Null -> ""
      | This prefix ->
        (match Value.recursive_force par prefix with
         | String prefix -> prefix
         | v -> Value.type_error ~loc ~expected:"a string" v)
    in
    { Entry.prefix; path })
  |> Parallel.Arrays.Iarray.to_iarray
;;

let to_value entries =
  Value.List
    (Iarray.map entries ~f:(fun { Entry.prefix; path } ->
       Value.Attrs
         { attrs =
             Ident.Map.of_alist_exn
               [ Ident.of_string "path", Value.String path
               ; Ident.of_string "prefix", Value.String prefix
               ]
         }))
;;

module Lookup_result = struct
  type t =
    | Found of File_path.Absolute.t
    | Not_found
    | Url of Entry.t
  [@@deriving sexp_of]
end

(* The rest of [path] after [prefix], if [prefix] is [path] or a leading component of it.
   A port of [LookupPath::Prefix::suffixIfPotentialMatch] from nix's libexpr/eval.cc. *)
let suffix_if_matches ~prefix path =
  let n = String.length prefix in
  let needs_separator = n > 0 && n < String.length path in
  if not (String.is_prefix path ~prefix)
  then None
  else if needs_separator && Char.( <> ) path.[n] '/'
  then None
  else Some (String.drop_prefix path (if needs_separator then n + 1 else n))
;;

let lookup entries path =
  let cwd = lazy (Filesystem_core.getcwd ()) in
  Iarray.find_map entries ~f:(fun ({ Entry.prefix; path = entry_path } as entry) ->
    match suffix_if_matches ~prefix path with
    | None -> None
    | Some _ when is_url entry_path -> Some (Lookup_result.Url entry)
    | Some suffix ->
      let dir =
        File_path.make_absolute ~under:(force cwd) (File_path.of_string entry_path)
      in
      let candidate =
        String.split suffix ~on:'/'
        |> List.filter ~f:(fun part -> not (String.is_empty part))
        |> List.fold ~init:dir ~f:(fun dir part ->
          File_path.Absolute.append_part dir (File_path.Part.of_string part))
        |> File_path.Absolute.simplify_dot_and_dot_dot_naively
      in
      if Filesystem_core.exists_exn (File_path.of_absolute candidate)
      then Some (Found (Filesystem_core.realpath_absolute candidate))
      else None)
  |> Option.value ~default:Lookup_result.Not_found
;;

let%expect_test "parse" =
  let test s = print_s [%sexp (parse s : Entry.t iarray)] in
  test "";
  [%expect {| () |}];
  test "/a:b=/c::d=e=f:";
  [%expect {| (((prefix "") (path /a)) ((prefix b) (path /c)) ((prefix d) (path e=f))) |}];
  test "/a:x=https://example.com/a.tar.gz:channel:nixos-unstable:y=flake:nixpkgs:/b";
  [%expect
    {|
    (((prefix "") (path /a)) ((prefix x) (path https://example.com/a.tar.gz))
     ((prefix "") (path channel:nixos-unstable))
     ((prefix y) (path flake:nixpkgs)) ((prefix "") (path /b)))
    |}]
;;

let%expect_test "suffix_if_matches" =
  let test ~prefix path =
    print_s [%sexp (suffix_if_matches ~prefix path : string option)]
  in
  test ~prefix:"" "foo/bar";
  [%expect {| (foo/bar) |}];
  test ~prefix:"foo" "foo";
  [%expect {| ("") |}];
  test ~prefix:"foo" "foo/bar";
  [%expect {| (bar) |}];
  test ~prefix:"foo" "foobar";
  [%expect {| () |}];
  test ~prefix:"foo/bar" "foo/bar/baz";
  [%expect {| (baz) |}];
  test ~prefix:"foo" "fo";
  [%expect {| () |}]
;;
