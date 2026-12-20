open! Core
open Expect_test_helpers_core
module Store_path = Nox.Store_path

(* The previous implementation, which followed Nix's code closely: canonicalize the path,
   then check its directory and base name *)
module Reference = struct
  let is_base32_char c =
    match c with
    | 'e' | 'o' | 'u' | 't' -> false
    | '0' .. '9' | 'a' .. 'z' -> true
    | _ -> false
  ;;

  let is_valid_name name =
    let is_name_char c =
      Char.is_alphanum c
      ||
      match c with
      | '+' | '-' | '.' | '_' | '?' | '=' -> true
      | _ -> false
    in
    (not (String.is_empty name))
    && String.length name <= 211
    && (not
          (List.mem [ "."; ".." ] name ~equal:String.equal
           || String.is_prefix name ~prefix:".-"
           || String.is_prefix name ~prefix:"..-"))
    && String.for_all name ~f:is_name_char
  ;;

  let canonicalize path =
    String.split path ~on:'/'
    |> List.fold ~init:[] ~f:(fun parts part ->
      match part, parts with
      | ("" | "."), _ -> parts
      | "..", _ :: parts -> parts
      | "..", [] -> []
      | part, parts -> part :: parts)
    |> List.rev
  ;;

  let parse path =
    if not (String.is_prefix path ~prefix:"/")
    then None
    else (
      match List.rev (canonicalize path) with
      | base_name :: dir_parts
        when String.equal ("/" ^ String.concat ~sep:"/" (List.rev dir_parts)) "/nix/store"
             && String.length base_name >= 33
             && String.for_all (String.prefix base_name 32) ~f:is_base32_char
             && is_valid_name (String.drop_prefix base_name 33) ->
        Some ("/nix/store/" ^ base_name)
      | _ -> None)
  ;;
end

let hash = "0123456789abcdfghijklmnpqrsvwxyz"

let test path =
  print_s [%sexp (Store_path.parse path |> Or_null.to_option : Store_path.t option)]
;;

let%expect_test "parse" =
  test [%string "/nix/store/%{hash}-foo"];
  [%expect {| (/nix/store/0123456789abcdfghijklmnpqrsvwxyz-foo) |}];
  (* Canonicalized *)
  test [%string "/nix//store/./x/../%{hash}-foo/"];
  [%expect {| (/nix/store/0123456789abcdfghijklmnpqrsvwxyz-foo) |}];
  (* In a subdirectory of a store path *)
  test [%string "/nix/store/%{hash}/foo"];
  [%expect {| () |}];
  test [%string "/nix/store/%{hash}-foo/bar"];
  [%expect {| () |}];
  (* The character after the hash isn't checked *)
  test [%string "/nix/store/%{hash}Xfoo"];
  [%expect {| (/nix/store/0123456789abcdfghijklmnpqrsvwxyzXfoo) |}];
  (* Not base32 *)
  test "/nix/store/0123456789abcdefghijklmnpqrsvwxy-foo";
  [%expect {| () |}];
  test [%string "/nix/store/%{hash}-.."];
  [%expect {| () |}];
  test [%string "/nix/store/%{hash}-..-foo"];
  [%expect {| () |}];
  test [%string "/nix/store/%{hash}-"];
  [%expect {| () |}];
  test [%string "nix/store/%{hash}-foo"];
  [%expect {| () |}]
;;

let%expect_test "[parse] agrees with the reference implementation" =
  (* Paths made of pieces that are likely to make valid or nearly valid store paths *)
  let pieces =
    [| ""
     ; "."
     ; ".."
     ; "nix"
     ; "store"
     ; hash ^ "-foo"
     ; hash ^ "-.."
     ; hash ^ "-..-x"
     ; hash ^ "-.-x"
     ; hash ^ ".drv"
     ; hash
     ; hash ^ "-a b"
     ; "0123456789abcdefghijklmnpqrsvwxy-foo"
     ; hash ^ "-" ^ String.make 211 'a'
     ; hash ^ "-" ^ String.make 212 'a'
    |]
  in
  let%quick_test prop (absolute : bool) (parts : int list) =
    let path =
      List.map parts ~f:(fun i -> pieces.(i % Array.length pieces))
      |> String.concat ~sep:"/"
    in
    let path = if absolute then "/" ^ path else path in
    (* Also the common case, so that it's tested often *)
    List.iter
      [ path; "/nix/store/" ^ path ]
      ~f:(fun path ->
        require_equal
          (module struct
            type t = string option [@@deriving equal, sexp_of]
          end)
          (Store_path.parse path
           |> Or_null.to_option
           |> Option.map ~f:Store_path.to_string)
          (Reference.parse path)
          ~message:path)
  in
  [%expect {| |}]
;;
