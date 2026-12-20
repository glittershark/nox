@@ portable

open! Core

(** Cryptographic hashes, and Nix's formats for them *)

module Algorithm : sig
  type t =
    | Md5
    | Sha1
    | Sha256
    | Sha512
  [@@deriving compare, equal, hash, sexp_of, enumerate]

  (** ["md5"], ["sha1"], ["sha256"] or ["sha512"] *)
  val parse_exn : loc:Location.t -> string -> t

  (** [parse_exn], but [Null] for an unknown algorithm *)
  val of_string : string -> t or_null

  val to_string : t -> string

  (** The size of a hash, in bytes *)
  val size : t -> int
end

module Format : sig
  type t =
    | Base16
    | Nix32 (** Nix's base 32 *)
    | Base64
    | Sri (** The algorithm, a [-], and base 64 *)
  [@@deriving compare, equal, sexp_of]

  (** ["base16"], ["nix32"] (or its old name ["base32"]), ["base64"] or ["sri"] *)
  val parse_exn : loc:Location.t -> string -> t
end

type t : immutable_data [@@deriving compare, equal, hash, sexp_of, globalize]

val algorithm : t -> Algorithm.t

(** A hash of all zero bytes, used in place of an empty hash *)
val zero : Algorithm.t -> t

(** The hash's bytes *)
val to_raw_string : t -> string

(** The hash of a string *)
val digest_string : Algorithm.t -> string @ local -> t @ local

(** A hash computed from pieces, for input that's too big to have in memory at once *)
module Incremental : sig
  type hash := t
  type t

  val create : Algorithm.t -> t
  val add_string : t -> string @ local -> unit
  val add_substring : t -> string @ local -> pos:int -> len:int -> unit

  (** The hash of everything added. [t] can't be used after this. *)
  val finish : t -> hash
end

(** The hash in [format]. Only [Sri] includes the algorithm, unless
    [~include_algorithm:true], which prefixes the others with the algorithm and a [:]. *)
val%template to_string : ?include_algorithm:bool -> t @ local -> Format.t -> string @ l
[@@alloc a @ l = (heap_global, stack_local)]

(** Nix's [Hash::parseAny]. Parses a hash in any format. The algorithm can be a prefix,
    ["<algorithm>:"] or (for base 64) ["<algorithm>-"], or [algorithm]. If both are given,
    they have to be the same. *)
val parse_exn : loc:Location.t -> string -> algorithm:Algorithm.t or_null -> t @ local

(** Nix's [compressHash]: [hash] folded into [size] bytes with xor *)
val%template compress : t @ local -> size:int -> string @ l
[@@alloc a @ l = (heap_global, stack_local)]

(** Nix's base 32 encoding of bytes, which is used for store paths *)
val%template nix32 : string @ local -> string @ l
[@@alloc a @ l = (heap_global, stack_local)]
