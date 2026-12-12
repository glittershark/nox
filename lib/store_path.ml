open! Core
open! Import

(* Nix's [StoreDirConfig::parseStorePath] and [StorePath::StorePath], for the default
   store directory. The character between the hash and the name isn't checked. *)
(* TODO: configurable? *)
let store_dir = "/nix/store"
let hash_len = 32
let max_name_len = 211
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

let name_chars =
  char_table ~f:(fun c ->
    Char.is_alphanum c
    ||
    match c with
    | '+' | '-' | '.' | '_' | '?' | '=' -> true
    | _ -> false)
;;

let is_base32_char c = Char.equal (String.unsafe_get base32_chars (Char.to_int c)) '1'
let is_name_char c = Char.equal (String.unsafe_get name_chars (Char.to_int c)) '1'

(* Whether [f] holds for every character of [s] in [\[pos, stop)] *)
let rec for_all_between s ~pos ~stop ~f =
  pos >= stop || (f (String.unsafe_get s pos) && for_all_between s ~pos:(pos + 1) ~stop ~f)
;;

(* Whether the rest of [s] from [pos] is a valid name *)
let is_valid_name s ~pos =
  let len = String.length s - pos in
  let has_prefix prefix =
    len >= String.length prefix && String.is_substring_at s ~pos ~substring:prefix
  in
  len >= 1
  && len <= max_name_len
  && (not (len = 1 && Char.equal s.[pos] '.'))
  && (not (len = 2 && has_prefix ".."))
  && (not (has_prefix ".-" || has_prefix "..-"))
  && for_all_between s ~pos ~stop:(String.length s) ~f:is_name_char
;;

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
  && is_valid_name path ~pos:(base_name + hash_len + 1)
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

let is_derivation path = String.is_suffix path ~suffix:".drv"
