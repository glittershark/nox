open! Core
open! Ox

module Context = struct
  type t = string list

  let of_list = Fn.id
  let to_list = Fn.id
end

(* The block's first field is the context. The bytes follow it, so the compiler is told
   that there's at least one unscanned word after the context, which makes [t] a mixed
   record with a scannable prefix of one field, like the blocks that the stubs allocate.
   [_data0] is never read as a field: blocks are only made by the stubs, and the bytes are
   read with [unsafe_get_byte]. *)
type t =
  { context : Context.t or_null
  ; _data0 : i64
  }

external of_string_stub
  :  Context.t or_null
  -> string
  -> t
  @@ portable
  = "nox_nix_string_of_string"

external to_string : t -> string @@ portable = "nox_nix_string_to_string"

external concat_stub
  :  Context.t or_null
  -> t
  -> t
  -> t
  @@ portable
  = "nox_nix_string_concat"

external sub_stub
  :  Context.t or_null
  -> t
  -> int
  -> int
  -> t
  @@ portable
  = "nox_nix_string_sub"

external equal : t -> t -> bool @@ portable = "nox_nix_string_equal" [@@noalloc]
external compare : t -> t -> int @@ portable = "nox_nix_string_compare" [@@noalloc]

(* [%obj_size] would be simpler, but flambda2 rejects it for mixed records *)
external length : t -> int @@ portable = "nox_nix_string_length" [@@noalloc]

(* The byte at [offset] bytes from the start of the block's first field.
   [Bytes.unsafe_get] works on any block, given an offset in bounds. Using
   [%bytes_unsafe_get] directly on a [t] is invalid code for flambda2, which knows that
   [t] isn't [bytes], but [Obj.magic] hides that. *)
let unsafe_get_byte (t : t) offset = Bytes.unsafe_get (Obj.magic t : Bytes.t) offset
let context t = t.context
let bytes_offset = 8
let or_null = Or_null.of_option
let unsafe_get t i = unsafe_get_byte t (bytes_offset + i)
let of_string ?context s = of_string_stub (or_null context) s
let concat ?context a b = concat_stub (or_null context) a b

let sub ?context t ~pos ~len =
  if pos < 0 || len < 0 || pos > length t - len
  then invalid_arg "Nix_string.sub"
  else sub_stub (or_null context) t pos len
;;
