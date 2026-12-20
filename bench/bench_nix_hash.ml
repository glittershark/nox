open! Core
module Nix_hash = Nox.Nix_hash

let string len = String.init len ~f:(fun i -> Char.of_int_exn (i % 256))
let small = string 32
let page = string 4096
let large = string 1_000_000
let sha256 = Nix_hash.digest_string Sha256 small |> [%globalize: Nix_hash.t]
let sha512 = Nix_hash.digest_string Sha512 small |> [%globalize: Nix_hash.t]

module%bench Digest = struct
  let%bench "sha256 of 32 bytes" = Nix_hash.digest_string Sha256 small
  let%bench "sha256 of 4KiB" = Nix_hash.digest_string Sha256 page
  let%bench "sha256 of 1MB" = Nix_hash.digest_string Sha256 large
  let%bench "sha512 of 32 bytes" = Nix_hash.digest_string Sha512 small
  let%bench "md5 of 32 bytes" = Nix_hash.digest_string Md5 small
end

module%bench To_string = struct
  let%bench "sha256 as base16" = Nix_hash.to_string sha256 Base16

  let%bench "sha256 as base16, with the algorithm" =
    Nix_hash.to_string ~include_algorithm:true sha256 Base16
  ;;

  let%bench "sha256 as nix32" = Nix_hash.to_string sha256 Nix32
  let%bench "sha256 as SRI" = Nix_hash.to_string sha256 Sri
  let%bench "sha512 as SRI" = Nix_hash.to_string sha512 Sri
end

module%bench Parse = struct
  let loc = Nox.Location.none
  let base16 = Nix_hash.to_string ~include_algorithm:true sha256 Base16
  let nix32 = Nix_hash.to_string ~include_algorithm:true sha256 Nix32
  let sri = Nix_hash.to_string sha256 Sri
  let%bench "sha256 from base16" = Nix_hash.parse_exn ~loc base16 ~algorithm:Null
  let%bench "sha256 from nix32" = Nix_hash.parse_exn ~loc nix32 ~algorithm:Null
  let%bench "sha256 from SRI" = Nix_hash.parse_exn ~loc sri ~algorithm:Null
end

module%bench Store_path = struct
  let%bench "make_text, small contents" =
    Nox.Store_path.make_text
      ~loc:Nox.Location.none
      ~name:"builder.sh"
      ~contents:small
      ~references:[::]
  ;;

  let%bench "compress and nix32" = Nix_hash.nix32 (Nix_hash.compress sha256 ~size:20)
end
