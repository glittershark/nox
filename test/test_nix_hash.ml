open! Core
open Expect_test_helpers_core
module Nix_hash = Nox.Nix_hash

let%expect_test "[Incremental] gives the same hash as [digest_string], however the input \
                 is split"
  =
  let%quick_test prop (s : string) (splits : int list) =
    List.iter Nix_hash.Algorithm.all ~f:(fun algorithm ->
      let hasher = Nix_hash.Incremental.create algorithm in
      let pos =
        List.fold splits ~init:0 ~f:(fun pos split ->
          let len = Int.min (split land 0xff) (String.length s - pos) in
          Nix_hash.Incremental.add_substring hasher s ~pos ~len;
          pos + len)
      in
      Nix_hash.Incremental.add_substring hasher s ~pos ~len:(String.length s - pos);
      require_equal
        (module Nix_hash)
        (Nix_hash.Incremental.finish hasher)
        (Nix_hash.digest_string algorithm s |> Nix_hash.globalize))
  in
  [%expect {| |}]
;;

let%expect_test "[Incremental.add_substring] checks its bounds" =
  let hasher = Nix_hash.Incremental.create Sha256 in
  require_does_raise (fun () ->
    Nix_hash.Incremental.add_substring hasher "abc" ~pos:2 ~len:2);
  [%expect
    {|
    ("Nix_hash.Incremental.add_substring: out of bounds"
     (pos    2)
     (len    2)
     (length 3))
    |}]
;;
