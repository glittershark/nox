open! Core
open! Import

module Algorithm = struct
  type t =
    | Md5
    | Sha1
    | Sha256
    | Sha512
  [@@deriving compare, equal, hash, sexp_of, enumerate, globalize]

  (* Nix's [parseHashAlgoOpt]. Nix also has BLAKE3, behind an experimental feature. *)
  let of_string : string -> t or_null = function
    | "md5" -> This Md5
    | "sha1" -> This Sha1
    | "sha256" -> This Sha256
    | "sha512" -> This Sha512
    | _ -> Null
  ;;

  (* Nix's [parseHashAlgo] *)
  let parse_exn ~loc algorithm =
    match of_string algorithm with
    | This algorithm -> algorithm
    | Null ->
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
[@@deriving compare, equal, hash, sexp_of, globalize]

let algorithm t = t.algorithm
let zero algorithm = { algorithm; raw = String.make (Algorithm.size algorithm) '\000' }
let to_raw_string t = t.raw

(* libcrypto's hashes, from nix_hash_stubs.c, which hash a string into bytes of the
   algorithm's size *)
module Stubs = struct
  external md5 : string @ local -> bytes @ local -> unit @@ portable = "caml_nox_md5"
  [@@noalloc]

  external sha1 : string @ local -> bytes @ local -> unit @@ portable = "caml_nox_sha1"
  [@@noalloc]

  external sha256
    :  string @ local
    -> bytes @ local
    -> unit
    @@ portable
    = "caml_nox_sha256"
  [@@noalloc]

  external sha512
    :  string @ local
    -> bytes @ local
    -> unit
    @@ portable
    = "caml_nox_sha512"
  [@@noalloc]
end

let digest_string (algorithm : Algorithm.t) s = exclave_
  let out = (Bytes.create [@alloc stack]) (Algorithm.size algorithm) in
  (match algorithm with
   | Md5 -> Stubs.md5 s out
   | Sha1 -> Stubs.sha1 s out
   | Sha256 -> Stubs.sha256 s out
   | Sha512 -> Stubs.sha512 s out);
  { algorithm; raw = Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out }
;;

module Incremental = struct
  (* libcrypto's incremental hashes, from nix_hash_stubs.c, which keep their context in
     bytes of the [ctx_size] *)
  module Stubs = struct
    external md5_ctx_size : unit -> int @@ portable = "caml_nox_md5_ctx_size" [@@noalloc]
    external md5_init : bytes -> unit @@ portable = "caml_nox_md5_init" [@@noalloc]

    external md5_update
      :  bytes
      -> string @ local
      -> int
      -> int
      -> unit
      @@ portable
      = "caml_nox_md5_update"
    [@@noalloc]

    external md5_final : bytes -> bytes @ local -> unit @@ portable = "caml_nox_md5_final"
    [@@noalloc]

    external sha1_ctx_size : unit -> int @@ portable = "caml_nox_sha1_ctx_size"
    [@@noalloc]

    external sha1_init : bytes -> unit @@ portable = "caml_nox_sha1_init" [@@noalloc]

    external sha1_update
      :  bytes
      -> string @ local
      -> int
      -> int
      -> unit
      @@ portable
      = "caml_nox_sha1_update"
    [@@noalloc]

    external sha1_final
      :  bytes
      -> bytes @ local
      -> unit
      @@ portable
      = "caml_nox_sha1_final"
    [@@noalloc]

    external sha256_ctx_size : unit -> int @@ portable = "caml_nox_sha256_ctx_size"
    [@@noalloc]

    external sha256_init : bytes -> unit @@ portable = "caml_nox_sha256_init" [@@noalloc]

    external sha256_update
      :  bytes
      -> string @ local
      -> int
      -> int
      -> unit
      @@ portable
      = "caml_nox_sha256_update"
    [@@noalloc]

    external sha256_final
      :  bytes
      -> bytes @ local
      -> unit
      @@ portable
      = "caml_nox_sha256_final"
    [@@noalloc]

    external sha512_ctx_size : unit -> int @@ portable = "caml_nox_sha512_ctx_size"
    [@@noalloc]

    external sha512_init : bytes -> unit @@ portable = "caml_nox_sha512_init" [@@noalloc]

    external sha512_update
      :  bytes
      -> string @ local
      -> int
      -> int
      -> unit
      @@ portable
      = "caml_nox_sha512_update"
    [@@noalloc]

    external sha512_final
      :  bytes
      -> bytes @ local
      -> unit
      @@ portable
      = "caml_nox_sha512_final"
    [@@noalloc]
  end

  type t =
    { algorithm : Algorithm.t
    ; ctx : bytes
    }

  let create (algorithm : Algorithm.t) =
    let ctx_size =
      match algorithm with
      | Md5 -> Stubs.md5_ctx_size ()
      | Sha1 -> Stubs.sha1_ctx_size ()
      | Sha256 -> Stubs.sha256_ctx_size ()
      | Sha512 -> Stubs.sha512_ctx_size ()
    in
    let ctx = Bytes.create ctx_size in
    (match algorithm with
     | Md5 -> Stubs.md5_init ctx
     | Sha1 -> Stubs.sha1_init ctx
     | Sha256 -> Stubs.sha256_init ctx
     | Sha512 -> Stubs.sha512_init ctx);
    { algorithm; ctx }
  ;;

  let add_substring t s ~pos ~len =
    if pos < 0 || len < 0 || pos > String.length s - len
    then
      raise_s
        [%message
          "Nix_hash.Incremental.add_substring: out of bounds"
            (pos : int)
            (len : int)
            ~length:(String.length s : int)];
    match t.algorithm with
    | Md5 -> Stubs.md5_update t.ctx s pos len
    | Sha1 -> Stubs.sha1_update t.ctx s pos len
    | Sha256 -> Stubs.sha256_update t.ctx s pos len
    | Sha512 -> Stubs.sha512_update t.ctx s pos len
  ;;

  let add_string t s = add_substring t s ~pos:0 ~len:(String.length s)

  let finish t =
    let out = Bytes.create (Algorithm.size t.algorithm) in
    (match t.algorithm with
     | Md5 -> Stubs.md5_final t.ctx out
     | Sha1 -> Stubs.sha1_final t.ctx out
     | Sha256 -> Stubs.sha256_final t.ctx out
     | Sha512 -> Stubs.sha512_final t.ctx out);
    { algorithm = t.algorithm
    ; raw = Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out
    }
  ;;
end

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
let%template create_with_prefix ~prefix len =
  (let out = (Bytes.create [@alloc a]) (String.length prefix + len) in
   Bytes.From_string.blit
     ~src:prefix
     ~src_pos:0
     ~dst:out
     ~dst_pos:0
     ~len:(String.length prefix);
   out)
  [@exclave_if_stack a]
[@@alloc a @ l = (heap_global, stack_local)]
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

  [%%template
  [@@@alloc.default a @ l = (heap_global, stack_local)]

  let encode ~prefix raw =
    let size = String.length raw in
    let offset = String.length prefix in
    (let out = (create_with_prefix [@alloc a]) ~prefix (length ~size) in
     for i = 0 to size - 1 do
       let b = byte raw i in
       Bytes.unsafe_set out (offset + (2 * i)) (String.unsafe_get chars (b lsr 4));
       Bytes.unsafe_set out (offset + (2 * i) + 1) (String.unsafe_get chars (b land 0xf))
     done;
     Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    [@exclave_if_stack a]
  ;;

  let rec decode_from s out i =
    if i = Bytes.length out
    then exclave_ This (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    else (
      let hi = digit digits (String.unsafe_get s (2 * i)) in
      let lo = digit digits (String.unsafe_get s ((2 * i) + 1)) in
      if hi = no_digit || lo = no_digit
      then Null
      else (
        Bytes.unsafe_set out i (Char.unsafe_of_int ((hi lsl 4) lor lo));
        exclave_ decode_from s out (i + 1)))
  ;;

  let decode s = exclave_
    decode_from s ((Bytes.create [@alloc a]) (String.length s / 2)) 0
  ;;]
end

(* Nix's base 32, from libutil/hash.cc. The first character encodes the last bits. *)
module Nix32 = struct
  let chars = "0123456789abcdfghijklmnpqrsvwxyz"
  let digits = alphabet_digits chars
  let length ~size = (((size * 8) - 1) / 5) + 1

  let%template encode ~prefix raw =
    let size = String.length raw in
    let len = length ~size in
    let offset = String.length prefix in
    (let out = (create_with_prefix [@alloc a]) ~prefix len in
     for k = 0 to len - 1 do
       let b = (len - 1 - k) * 5 in
       let i = b lsr 3 in
       let j = b land 7 in
       let c =
         (byte raw i lsr j) lor if i >= size - 1 then 0 else byte raw (i + 1) lsl (8 - j)
       in
       Bytes.unsafe_set out (offset + k) (String.unsafe_get chars (c land 0x1f))
     done;
     Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    [@exclave_if_stack a]
  [@@alloc a @ l = (heap_global, stack_local)]
  ;;

  let or_byte raw i x =
    Bytes.unsafe_set
      raw
      i
      (Char.unsafe_of_int (Char.to_int (Bytes.unsafe_get raw i) lor (x land 0xff)))
  ;;

  (* [length ~size] characters always fit in [size] bytes, so [i] is in bounds *)
  let%template rec decode_from s (raw @ l) k =
    (let len = String.length s in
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
           (decode_from [@mode l]) s raw (k + 1))
         else if digit lsr (8 - j) <> 0
         then Null
         else (decode_from [@mode l]) s raw (k + 1))))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  [@@mode l = (local, global)]
  ;;

  let%template decode s ~size =
    (if String.length s <> length ~size
     then Null
     else (decode_from [@mode l]) s ((Bytes.make [@alloc a]) size '\000') 0 [@nontail])
    [@exclave_if_stack a]
  [@@alloc a @ l = (heap_global, stack_local)]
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

  let%template encode ~prefix raw =
    let size = String.length raw in
    let offset = String.length prefix in
    let full_groups = size / 3 in
    (let out = (create_with_prefix [@alloc a]) ~prefix (length ~size) in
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
     Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
    [@exclave_if_stack a]
  [@@alloc a @ l = (heap_global, stack_local)]
  ;;

  (* Decodes [s] up to [stop] into [out], from character [k] and byte [i], with [count]
     bits left over in [bits] *)
  let%template rec decode_from s ~stop (out @ l) ~k ~i ~bits ~count =
    (if k = stop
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
           (decode_from [@mode l]) s ~stop out ~k:(k + 1) ~i:(i + 1) ~bits ~count)
         else (decode_from [@mode l]) s ~stop out ~k:(k + 1) ~i ~bits ~count)))
    [@exclave_if_local l ~reasons:[ May_return_regional ]]
  [@@mode l = (local, global)]
  ;;

  (* Trailing ['='] is padding *)
  let rec unpadded_length s len =
    if len > 0 && Char.equal (String.unsafe_get s (len - 1)) '='
    then unpadded_length s (len - 1)
    else len
  ;;

  let%template decode s =
    (let stop = unpadded_length s (String.length s) in
     (decode_from [@mode l])
       s
       ~stop
       ((Bytes.create [@alloc a]) (stop * 6 / 8))
       ~k:0
       ~i:0
       ~bits:0
       ~count:0 [@nontail])
    [@exclave_if_stack a]
  [@@alloc a @ l = (heap_global, stack_local)]
  ;;
end

let%template to_string ?(include_algorithm = false) t (format : Format.t) =
  (let algorithm_then sep = exclave_
     (String.append [@alloc stack]) (Algorithm.to_string t.algorithm) sep
   in
   let prefix = if include_algorithm then algorithm_then ":" else "" in
   match format with
   | Base16 -> (Base16.encode [@alloc a]) ~prefix t.raw [@nontail]
   | Nix32 -> (Nix32.encode [@alloc a]) ~prefix t.raw [@nontail]
   | Base64 -> (Base64.encode [@alloc a]) ~prefix t.raw [@nontail]
   | Sri -> (Base64.encode [@alloc a]) ~prefix:(algorithm_then "-") t.raw [@nontail])
  [@exclave_if_stack a]
[@@alloc a @ l = (heap_global, stack_local)]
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
  let decoded ~what (decoded @ local) = exclave_
    match decoded with
    | This raw when String.length raw = size -> stack_ { algorithm; raw }
    | _ -> Diagnostic.raise ~loc [%string "invalid %{what} hash '%{rest}'"]
  in
  exclave_
  if (not is_sri) && len = Base16.length ~size
  then decoded ~what:"base-16" ((Base16.decode [@alloc stack]) rest) [@nontail]
  else if (not is_sri) && len = Nix32.length ~size
  then decoded ~what:"base-32" ((Nix32.decode [@alloc stack]) rest ~size)
  else if is_sri || len = Base64.length ~size
  then
    decoded
      ~what:(if is_sri then "SRI" else "base-64")
      ((Base64.decode [@alloc stack]) rest)
  else
    Diagnostic.raise
      ~loc
      [%string
        "hash '%{rest}' has wrong length for hash algorithm '%{Algorithm.to_string \
         algorithm}'"]
;;

let%template compress t ~size =
  (let out = (Bytes.make [@alloc a]) size '\000' in
   for i = 0 to String.length t.raw - 1 do
     let j = i % size in
     Bytes.unsafe_set
       out
       j
       (Char.unsafe_of_int (Char.to_int (Bytes.unsafe_get out j) lxor byte t.raw i))
   done;
   Bytes.unsafe_to_string ~no_mutation_while_string_reachable:out)
  [@exclave_if_stack a]
[@@alloc a @ l = (heap_global, stack_local)]
;;

let%template nix32 raw = (Nix32.encode [@alloc a]) ~prefix:"" raw [@exclave_if_stack a]
[@@alloc a @ l = (heap_global, stack_local)]
;;
