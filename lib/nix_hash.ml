open! Core
open! Import

module Algorithm = struct
  type t =
    | Md5
    | Sha1
    | Sha256
    | Sha512
  [@@deriving compare, equal, sexp_of, enumerate]

  (* Nix's [parseHashAlgo]. Nix also has BLAKE3, behind an experimental feature. *)
  let parse_exn ~loc = function
    | "md5" -> Md5
    | "sha1" -> Sha1
    | "sha256" -> Sha256
    | "sha512" -> Sha512
    | algorithm ->
      Diagnostic.raise
        ~loc
        [%string
          "unknown hash algorithm '%{algorithm}', expect 'blake3', 'md5', 'sha1', \
           'sha256', or 'sha512'"]
  ;;

  let to_string = function
    | Md5 -> "md5"
    | Sha1 -> "sha1"
    | Sha256 -> "sha256"
    | Sha512 -> "sha512"
  ;;

  let size = function
    | Md5 -> 16
    | Sha1 -> 20
    | Sha256 -> 32
    | Sha512 -> 64
  ;;
end

module Format = struct
  type t =
    | Base16
    | Nix32
    | Base64
    | Sri
  [@@deriving compare, equal, sexp_of]

  (* Nix's [parseHashFormat]. Nix warns that ["base32"] is a deprecated alias. *)
  let parse_exn ~loc = function
    | "base16" -> Base16
    | "nix32" | "base32" -> Nix32
    | "base64" -> Base64
    | "sri" -> Sri
    | format ->
      Diagnostic.raise
        ~loc
        [%string
          "unknown hash format '%{format}', expect 'base16', 'base32', 'base64', or 'sri'"]
  ;;
end

type t =
  { algorithm : Algorithm.t
  ; raw : string
  }
[@@deriving compare, equal, sexp_of]

let algorithm t = t.algorithm
let to_raw_string t = t.raw

(* digestif's C implementations, which hash into a context in a [bytes] *)
module Stubs = struct
  external md5_ctx_size : unit -> int @@ portable = "caml_digestif_md5_ctx_size"
  [@@noalloc]

  external md5_init : bytes @ local -> unit @@ portable = "caml_digestif_md5_st_init"
  [@@noalloc]

  external md5_update
    :  bytes @ local
    -> bytes
    -> int
    -> int
    -> unit
    @@ portable
    = "caml_digestif_md5_st_update"
  [@@noalloc]

  external md5_finalize
    :  bytes @ local
    -> bytes
    -> int
    -> unit
    @@ portable
    = "caml_digestif_md5_st_finalize"
  [@@noalloc]

  external sha1_ctx_size : unit -> int @@ portable = "caml_digestif_sha1_ctx_size"
  [@@noalloc]

  external sha1_init : bytes @ local -> unit @@ portable = "caml_digestif_sha1_st_init"
  [@@noalloc]

  external sha1_update
    :  bytes @ local
    -> bytes
    -> int
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha1_st_update"
  [@@noalloc]

  external sha1_finalize
    :  bytes @ local
    -> bytes
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha1_st_finalize"
  [@@noalloc]

  external sha256_ctx_size : unit -> int @@ portable = "caml_digestif_sha256_ctx_size"
  [@@noalloc]

  external sha256_init
    :  bytes @ local
    -> unit
    @@ portable
    = "caml_digestif_sha256_st_init"
  [@@noalloc]

  external sha256_update
    :  bytes @ local
    -> bytes
    -> int
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha256_st_update"
  [@@noalloc]

  external sha256_finalize
    :  bytes @ local
    -> bytes
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha256_st_finalize"
  [@@noalloc]

  external sha512_ctx_size : unit -> int @@ portable = "caml_digestif_sha512_ctx_size"
  [@@noalloc]

  external sha512_init
    :  bytes @ local
    -> unit
    @@ portable
    = "caml_digestif_sha512_st_init"
  [@@noalloc]

  external sha512_update
    :  bytes @ local
    -> bytes
    -> int
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha512_st_update"
  [@@noalloc]

  external sha512_finalize
    :  bytes @ local
    -> bytes
    -> int
    -> unit
    @@ portable
    = "caml_digestif_sha512_st_finalize"
  [@@noalloc]
end

(* The contexts' sizes are fixed, so they're looked up once *)
let md5_ctx_size = Stubs.md5_ctx_size ()
let sha1_ctx_size = Stubs.sha1_ctx_size ()
let sha256_ctx_size = Stubs.sha256_ctx_size ()
let sha512_ctx_size = Stubs.sha512_ctx_size ()

let digest_string (algorithm : Algorithm.t) s =
  (* The stubs only read the input *)
  let input = Bytes.unsafe_of_string_promise_no_mutation s in
  let len = String.length s in
  let out = Bytes.create (Algorithm.size algorithm) in
  (* The context is only used here, so it's on the stack *)
  (match algorithm with
   | Md5 ->
     let ctx = Bytes.create_local md5_ctx_size in
     Stubs.md5_init ctx;
     Stubs.md5_update ctx input 0 len;
     Stubs.md5_finalize ctx out 0
   | Sha1 ->
     let ctx = Bytes.create_local sha1_ctx_size in
     Stubs.sha1_init ctx;
     Stubs.sha1_update ctx input 0 len;
     Stubs.sha1_finalize ctx out 0
   | Sha256 ->
     let ctx = Bytes.create_local sha256_ctx_size in
     Stubs.sha256_init ctx;
     Stubs.sha256_update ctx input 0 len;
     Stubs.sha256_finalize ctx out 0
   | Sha512 ->
     let ctx = Bytes.create_local sha512_ctx_size in
     Stubs.sha512_init ctx;
     Stubs.sha512_update ctx input 0 len;
     Stubs.sha512_finalize ctx out 0);
  { algorithm; raw = Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out }
;;

let byte s i = Char.to_int (String.unsafe_get s i)

(* A table of digits indexed by character, with [no_digit] for characters that aren't
   digits, which is cheaper than matching or searching for each character *)
let no_digit = 0xff

let digit_table ~(f : char -> int or_null) =
  String.init 256 ~f:(fun c ->
    match f (Char.of_int_exn c) with
    | This digit -> Char.of_int_exn digit
    | Null -> Char.of_int_exn no_digit)
;;

(* The digits of an alphabet, the characters in order *)
let alphabet_digits chars =
  digit_table ~f:(fun c ->
    match String.index chars c with
    | Some digit -> This digit
    | None -> Null)
;;

(* A buffer for [len] encoded characters after [prefix] *)
let create_with_prefix ~prefix len =
  let out = Bytes.create (String.length prefix + len) in
  Bytes.From_string.blit
    ~src:prefix
    ~src_pos:0
    ~dst:out
    ~dst_pos:0
    ~len:(String.length prefix);
  out
;;

let digit table c = Char.to_int (String.unsafe_get table (Char.to_int c))

(* The decoders below are loops over top-level functions, rather than local closures with
   exceptions, which would allocate *)

module Base16 = struct
  let chars = "0123456789abcdef"

  let digits =
    digit_table ~f:(function
      | '0' .. '9' as c -> This (Char.to_int c - Char.to_int '0')
      | 'a' .. 'f' as c -> This (Char.to_int c - Char.to_int 'a' + 10)
      | 'A' .. 'F' as c -> This (Char.to_int c - Char.to_int 'A' + 10)
      | _ -> Null)
  ;;

  let length ~size = size * 2

  let encode ~prefix raw =
    let size = String.length raw in
    let out = create_with_prefix ~prefix (length ~size) in
    let offset = String.length prefix in
    for i = 0 to size - 1 do
      let b = byte raw i in
      Bytes.unsafe_set out (offset + (2 * i)) (String.unsafe_get chars (b lsr 4));
      Bytes.unsafe_set out (offset + (2 * i) + 1) (String.unsafe_get chars (b land 0xf))
    done;
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out
  ;;

  let rec decode_from s out i =
    if i = Bytes.length out
    then This (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    else (
      let hi = digit digits (String.unsafe_get s (2 * i)) in
      let lo = digit digits (String.unsafe_get s ((2 * i) + 1)) in
      if hi = no_digit || lo = no_digit
      then Null
      else (
        Bytes.unsafe_set out i (Char.unsafe_of_int ((hi lsl 4) lor lo));
        decode_from s out (i + 1)))
  ;;

  let decode s = decode_from s (Bytes.create (String.length s / 2)) 0
end

(* Nix's base 32, from libutil/hash.cc. The first character encodes the last bits. *)
module Nix32 = struct
  let chars = "0123456789abcdfghijklmnpqrsvwxyz"
  let digits = alphabet_digits chars
  let length ~size = (((size * 8) - 1) / 5) + 1

  let encode ~prefix raw =
    let size = String.length raw in
    let len = length ~size in
    let out = create_with_prefix ~prefix len in
    let offset = String.length prefix in
    for k = 0 to len - 1 do
      let b = (len - 1 - k) * 5 in
      let i = b lsr 3 in
      let j = b land 7 in
      let c =
        (byte raw i lsr j) lor if i >= size - 1 then 0 else byte raw (i + 1) lsl (8 - j)
      in
      Bytes.unsafe_set out (offset + k) (String.unsafe_get chars (c land 0x1f))
    done;
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out
  ;;

  let or_byte raw i x =
    Bytes.unsafe_set
      raw
      i
      (Char.unsafe_of_int (Char.to_int (Bytes.unsafe_get raw i) lor (x land 0xff)))
  ;;

  (* [length ~size] characters always fit in [size] bytes, so [i] is in bounds *)
  let rec decode_from s raw k =
    let len = String.length s in
    let size = Bytes.length raw in
    if k = len
    then This (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:raw)
    else (
      let digit = digit digits (String.unsafe_get s k) in
      let b = (len - 1 - k) * 5 in
      let i = b lsr 3 in
      let j = b land 7 in
      if digit = no_digit
      then Null
      else (
        or_byte raw i (digit lsl j);
        if i < size - 1
        then (
          or_byte raw (i + 1) (digit lsr (8 - j));
          decode_from s raw (k + 1))
        else if digit lsr (8 - j) <> 0
        then Null
        else decode_from s raw (k + 1)))
  ;;

  let decode s ~size =
    if String.length s <> length ~size
    then Null
    else decode_from s (Bytes.make size '\000') 0
  ;;
end

module Base64 = struct
  let chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  let digits = alphabet_digits chars
  let length ~size = ((4 * size / 3) + 3) land lnot 3

  (* Writes the 4 characters for the 3 bytes in [bits] at [pos], the first [n] of which
     are real, with [=] for the rest *)
  let write_group out ~pos bits ~n =
    let char k =
      if k <= n
      then String.unsafe_get chars ((bits lsr (18 - (6 * k))) land 0x3f)
      else '='
    in
    Bytes.unsafe_set out pos (char 0);
    Bytes.unsafe_set out (pos + 1) (char 1);
    Bytes.unsafe_set out (pos + 2) (char 2);
    Bytes.unsafe_set out (pos + 3) (char 3)
  ;;

  let encode ~prefix raw =
    let size = String.length raw in
    let out = create_with_prefix ~prefix (length ~size) in
    let offset = String.length prefix in
    let full_groups = size / 3 in
    for group = 0 to full_groups - 1 do
      let i = 3 * group in
      write_group
        out
        ~pos:(offset + (4 * group))
        ((byte raw i lsl 16) lor (byte raw (i + 1) lsl 8) lor byte raw (i + 2))
        ~n:3
    done;
    (* The last 1 or 2 bytes, if [size] isn't a multiple of 3 *)
    let i = 3 * full_groups in
    (match size - i with
     | 1 -> write_group out ~pos:(offset + (4 * full_groups)) (byte raw i lsl 16) ~n:1
     | 2 ->
       write_group
         out
         ~pos:(offset + (4 * full_groups))
         ((byte raw i lsl 16) lor (byte raw (i + 1) lsl 8))
         ~n:2
     | _ -> ());
    Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out
  ;;

  (* Decodes [s] up to [stop] into [out], from character [k] and byte [i], with [count]
     bits left over in [bits] *)
  let rec decode_from s ~stop out ~k ~i ~bits ~count =
    if k = stop
    then This (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    else (
      let digit = digit digits (String.unsafe_get s k) in
      if digit = no_digit
      then Null
      else (
        let bits = (bits lsl 6) lor digit land 0xffff in
        let count = count + 6 in
        if count >= 8
        then (
          let count = count - 8 in
          Bytes.unsafe_set out i (Char.unsafe_of_int ((bits lsr count) land 0xff));
          decode_from s ~stop out ~k:(k + 1) ~i:(i + 1) ~bits ~count)
        else decode_from s ~stop out ~k:(k + 1) ~i ~bits ~count))
  ;;

  (* Trailing ['='] is padding *)
  let rec unpadded_length s len =
    if len > 0 && Char.equal (String.unsafe_get s (len - 1)) '='
    then unpadded_length s (len - 1)
    else len
  ;;

  let decode s =
    let stop = unpadded_length s (String.length s) in
    decode_from s ~stop (Bytes.create (stop * 6 / 8)) ~k:0 ~i:0 ~bits:0 ~count:0
  ;;
end

let to_string ?(include_algorithm = false) t (format : Format.t) =
  let algorithm_then sep = Algorithm.to_string t.algorithm ^ sep in
  let prefix = if include_algorithm then algorithm_then ":" else "" in
  match format with
  | Base16 -> Base16.encode ~prefix t.raw
  | Nix32 -> Nix32.encode ~prefix t.raw
  | Base64 -> Base64.encode ~prefix t.raw
  | Sri -> Base64.encode ~prefix:(algorithm_then "-") t.raw
;;

let parse_exn ~loc original ~(algorithm : Algorithm.t or_null) =
  (* An algorithm before a [:], or before a [-] for SRI *)
  let #(prefix, rest, is_sri) =
    match String.lsplit2 original ~on:':' with
    | Some (prefix, rest) -> #(This (Algorithm.parse_exn ~loc prefix), rest, false)
    | None ->
      (match String.lsplit2 original ~on:'-' with
       | Some (prefix, rest) -> #(This (Algorithm.parse_exn ~loc prefix), rest, true)
       | None -> #(Null, original, false))
  in
  let algorithm =
    match prefix, algorithm with
    | This prefix, This algorithm when not (Algorithm.equal prefix algorithm) ->
      Diagnostic.raise
        ~loc
        [%string "hash '%{original}' should have type '%{Algorithm.to_string algorithm}'"]
    | This algorithm, _ | Null, This algorithm -> algorithm
    | Null, Null ->
      Diagnostic.raise
        ~loc
        [%string
          "hash '%{rest}' does not include a type, nor is the type otherwise known from \
           context"]
  in
  let size = Algorithm.size algorithm in
  let len = String.length rest in
  let decoded ~what decoded =
    match decoded with
    | This raw when String.length raw = size -> { algorithm; raw }
    | _ -> Diagnostic.raise ~loc [%string "invalid %{what} hash '%{rest}'"]
  in
  if (not is_sri) && len = Base16.length ~size
  then decoded ~what:"base-16" (Base16.decode rest)
  else if (not is_sri) && len = Nix32.length ~size
  then decoded ~what:"base-32" (Nix32.decode rest ~size)
  else if is_sri || len = Base64.length ~size
  then decoded ~what:(if is_sri then "SRI" else "base-64") (Base64.decode rest)
  else
    Diagnostic.raise
      ~loc
      [%string
        "hash '%{rest}' has wrong length for hash algorithm '%{Algorithm.to_string \
         algorithm}'"]
;;

let compress t ~size =
  let out = Bytes.make size '\000' in
  for i = 0 to String.length t.raw - 1 do
    let j = i % size in
    Bytes.unsafe_set
      out
      j
      (Char.unsafe_of_int (Char.to_int (Bytes.unsafe_get out j) lxor byte t.raw i))
  done;
  Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out
;;

let nix32 raw = Nix32.encode ~prefix:"" raw
