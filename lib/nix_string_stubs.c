/* Allocation and comparison for [Nix_string.t]: a mixed block whose first field is the
   string's context (a scanned value), followed by the string's bytes (not scanned).

   The bytes are laid out like an OCaml string's: padded to a whole number of words, with
   at least one byte of padding, and the last byte of the block saying how many bytes of
   padding there are before it. So the length is
   [(wosize - 1) * sizeof(value) - 1 - last_byte].

   This only works in native code. Bytecode doesn't have mixed blocks (it marks them with
   a sentinel and scans every field), and would scan the bytes as values. */

#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

/* This depends on the layout of mixed blocks: the scannable prefix length in the
   header's reserved bits, and the flat suffix after it. */
Assert_mixed_block_layout_v6;

#define Data_val(v) ((char *)&Field((v), 1))

static mlsize_t length_val(value v)
{
  mlsize_t data_bytes = (Wosize_val(v) - 1) * sizeof(value);
  return data_bytes - 1 - (unsigned char)Data_val(v)[data_bytes - 1];
}

/* Allocate a block for [len] bytes with context [*ctx]. [ctx] is a pointer to a
   registered root, since allocating can move it. The bytes are uninitialized, apart from
   the padding. */
static value alloc(mlsize_t len, value *ctx)
{
  mlsize_t data_wosize = (len + sizeof(value)) / sizeof(value);
  mlsize_t wosize = 1 + data_wosize;
  value res;
  if (wosize <= Max_young_wosize) {
    res = caml_alloc_small_with_reserved(
      wosize, 0, Reserved_mixed_block_scannable_wosize_native(1));
    Field(res, 0) = *ctx;
  } else {
    res = caml_alloc_mixed_shr_check_gc(wosize, 0, 1);
    caml_initialize(&Field(res, 0), *ctx);
  }
  mlsize_t data_bytes = data_wosize * sizeof(value);
  Field(res, wosize - 1) = 0;
  Data_val(res)[data_bytes - 1] = (char)(data_bytes - 1 - len);
  return res;
}

value nox_nix_string_of_string(value ctx, value s)
{
  CAMLparam2(ctx, s);
  mlsize_t len = caml_string_length(s);
  value res = alloc(len, &ctx);
  memcpy(Data_val(res), String_val(s), len);
  CAMLreturn(res);
}

value nox_nix_string_to_string(value t)
{
  CAMLparam1(t);
  mlsize_t len = length_val(t);
  value res = caml_alloc_string(len);
  memcpy((char *)Bytes_val(res), Data_val(t), len);
  CAMLreturn(res);
}

value nox_nix_string_concat(value ctx, value a, value b)
{
  CAMLparam3(ctx, a, b);
  mlsize_t len_a = length_val(a);
  mlsize_t len_b = length_val(b);
  value res = alloc(len_a + len_b, &ctx);
  memcpy(Data_val(res), Data_val(a), len_a);
  memcpy(Data_val(res) + len_a, Data_val(b), len_b);
  CAMLreturn(res);
}

value nox_nix_string_sub(value ctx, value t, value v_pos, value v_len)
{
  CAMLparam2(ctx, t);
  mlsize_t len = Long_val(v_len);
  value res = alloc(len, &ctx);
  memcpy(Data_val(res), Data_val(t) + Long_val(v_pos), len);
  CAMLreturn(res);
}

value nox_nix_string_length(value t)
{
  return Val_long(length_val(t));
}

value nox_nix_string_compare(value a, value b)
{
  mlsize_t len_a = length_val(a);
  mlsize_t len_b = length_val(b);
  int res = memcmp(Data_val(a), Data_val(b), len_a < len_b ? len_a : len_b);
  if (res != 0) return Val_int(res < 0 ? -1 : 1);
  return Val_int(len_a < len_b ? -1 : len_a > len_b ? 1 : 0);
}

value nox_nix_string_equal(value a, value b)
{
  mlsize_t len_a = length_val(a);
  return Val_bool(len_a == length_val(b)
                  && memcmp(Data_val(a), Data_val(b), len_a) == 0);
}
