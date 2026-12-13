open! Core
open! Import

(* Nix's [StoreDirConfig::parseStorePath] and [StorePath::StorePath], for the default
   store directory. The character between the hash and the name isn't checked. *)
(* TODO: configurable? *)
let store_dir = "/nix/store"
let hash_len = 32
let store_dir_prefix = store_dir ^ "/"

(* Tables of which characters are allowed, indexed by character, which is cheaper than
   comparing each character with ranges *)
let char_table ~f =
  String.init 256 ~f:(fun i -> if f (Char.of_int_exn i) then '1' else '0')
;;

let base32_chars =
  char_table ~f:(function
    | 'e' | 'o' | 'u' | 't' -> false
    | '0' .. '9' | 'a' .. 'z' -> true
    | _ -> false)
;;

let is_base32_char c = Char.equal (String.unsafe_get base32_chars (Char.to_int c)) '1'

(* Whether [f] holds for every character of [s] in [\[pos, stop)] *)
let rec for_all_between s ~pos ~stop ~f =
  pos >= stop || (f (String.unsafe_get s pos) && for_all_between s ~pos:(pos + 1) ~stop ~f)
;;

module Name = struct
  let max_len = 211

  let chars =
    char_table ~f:(fun c ->
      Char.is_alphanum c
      ||
      match c with
      | '+' | '-' | '.' | '_' | '?' | '=' -> true
      | _ -> false)
  ;;

  let is_char c = Char.equal (String.unsafe_get chars (Char.to_int c)) '1'

  (* Whether the rest of [s] from [pos] is a valid name *)
  let is_valid s ~pos =
    let len = String.length s - pos in
    let has_prefix prefix =
      len >= String.length prefix && String.is_substring_at s ~pos ~substring:prefix
    in
    len >= 1
    && len <= max_len
    && (not (len = 1 && Char.equal s.[pos] '.'))
    && (not (len = 2 && has_prefix ".."))
    && (not (has_prefix ".-" || has_prefix "..-"))
    && for_all_between s ~pos ~stop:(String.length s) ~f:is_char
  ;;

  (* Nix's [checkName]. Checks are in the same order, so the message is the same. *)
  let error name =
    let len = String.length name in
    let not_valid = [%string "name '%{name}' is not valid"] in
    let first_component component =
      This
        [%string
          "%{not_valid}: first dash-separated component must not be '%{component}'"]
    in
    if len = 0
    then This "name must not be empty"
    else if len > max_len
    then This [%string "name '%{name}' must be no longer than %{max_len#Int} characters"]
    else if len = 1 && Char.equal name.[0] '.'
    then This not_valid
    else if String.is_prefix name ~prefix:".-"
    then first_component "."
    else if len = 2 && String.equal name ".."
    then This not_valid
    else if String.is_prefix name ~prefix:"..-"
    then first_component ".."
    else (
      match String.find name ~f:(fun c -> not (is_char c)) with
      | Some c -> This [%string "name '%{name}' contains illegal character '%{c#Char}'"]
      | None -> Null)
  ;;
end

(* Whether [path] is [store_dir], a slash and a valid base name, so that it's a store path
   that's already canonical. Doesn't allocate. *)
let is_canonical_store_path path =
  let base_name = String.length store_dir_prefix in
  String.is_prefix path ~prefix:store_dir_prefix
  && String.length path >= base_name + hash_len + 1
  && for_all_between path ~pos:base_name ~stop:(base_name + hash_len) ~f:is_base32_char
  (* Nix doesn't check the character after the hash, but it can't be a slash here, since
     then [path] would be in a subdirectory *)
  && (not (Char.equal path.[base_name + hash_len] '/'))
  && Name.is_valid path ~pos:(base_name + hash_len + 1)
;;

(* Nix's [canonPath], for an absolute path: without [.], [..] or repeated slashes *)
let canonicalize path =
  String.split path ~on:'/'
  |> List.fold ~init:[] ~f:(fun parts part ->
    match part, parts with
    | ("" | "."), _ -> parts
    | "..", _ :: parts -> parts
    | "..", [] -> []
    | part, parts -> part :: parts)
  |> List.rev
  |> String.concat ~sep:"/"
  |> String.( ^ ) "/"
;;

let parse path =
  if is_canonical_store_path path
  then This path
  else if not (String.is_prefix path ~prefix:"/")
  then Null
  else (
    (* Paths are usually canonical already, so this is rare *)
    let path = canonicalize path in
    if is_canonical_store_path path then This path else Null)
;;

let base_name path = String.chop_prefix_if_exists path ~prefix:store_dir_prefix

(* Nix's [StoreDirConfig::makeStorePath] *)
let make ~type_ ~hash ~name =
  let fingerprint =
    (String.concat [@alloc stack])
      [ type_
      ; ":"
      ; (Nix_hash.to_string [@alloc stack]) ~include_algorithm:true hash Base16
      ; ":"
      ; store_dir
      ; ":"
      ; name
      ]
  in
  let hash =
    (Nix_hash.compress [@alloc stack])
      (Nix_hash.digest_string Sha256 fingerprint)
      ~size:20
  in
  String.concat
    [ store_dir_prefix; (Nix_hash.nix32 [@alloc stack]) hash; "-"; name ] [@nontail]
;;

(* Nix's [StoreDirConfig::makeTextPath]. The type includes the references, in order. *)
let make_text ~name ~contents ~references =
  (* ["text"], then [":"] and each reference *)
  let type_ =
    let length =
      Iarray.fold references ~init:4 ~f:(fun length reference ->
        length + 1 + String.length reference)
    in
    let type_ = (Bytes.create [@alloc stack]) length in
    Bytes.From_string.blit ~src:"text" ~src_pos:0 ~dst:type_ ~dst_pos:0 ~len:4;
    ignore
      (Iarray.fold references ~init:4 ~f:(fun pos reference ->
         let len = String.length reference in
         Bytes.unsafe_set type_ pos ':';
         Bytes.From_string.blit
           ~src:reference
           ~src_pos:0
           ~dst:type_
           ~dst_pos:(pos + 1)
           ~len;
         pos + 1 + len)
       : int);
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:type_
  in
  make ~type_ ~hash:(Nix_hash.digest_string Sha256 contents) ~name [@nontail]
;;

let is_derivation path = String.is_suffix path ~suffix:".drv"
