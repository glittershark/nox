/* Hashes from OpenSSL's libcrypto, which uses the CPU's SHA instructions where it has
   them. These are the same low-level functions that Nix's libutil/hash.cc uses. OpenSSL 3
   deprecates them in favour of EVP, but EVP, including the one-shot [SHA256] and so on,
   looks the algorithm up by name for every hash, which costs more than hashing a short
   string. */
#define OPENSSL_SUPPRESS_DEPRECATED

#include <openssl/md5.h>
#include <openssl/sha.h>

#include <caml/mlvalues.h>

/* Hashes the string [input] into [out], which must be big enough for the hash. Doesn't
   allocate or raise, so the externals are [@@noalloc]. */
#define DIGEST(name, ctx_type, prefix)                                         \
  value caml_nox_##name(value input, value out) {                              \
    ctx_type ctx;                                                              \
    prefix##_Init(&ctx);                                                       \
    prefix##_Update(&ctx, String_val(input), caml_string_length(input));       \
    prefix##_Final(Bytes_val(out), &ctx);                                      \
    return Val_unit;                                                           \
  }

DIGEST(md5, MD5_CTX, MD5)
DIGEST(sha1, SHA_CTX, SHA1)
DIGEST(sha256, SHA256_CTX, SHA256)
DIGEST(sha512, SHA512_CTX, SHA512)

/* Incremental hashing. The context is kept in OCaml bytes of [caml_nox_<name>_ctx_size]
   bytes, which the GC can move, since the contexts don't point into themselves. None of
   these allocate or raise. */
#define INCREMENTAL(name, ctx_type, prefix)                                    \
  value caml_nox_##name##_ctx_size(value unit) {                               \
    (void)unit;                                                                \
    return Val_long(sizeof(ctx_type));                                         \
  }                                                                            \
  value caml_nox_##name##_init(value ctx) {                                    \
    prefix##_Init((ctx_type *)Bytes_val(ctx));                                 \
    return Val_unit;                                                           \
  }                                                                            \
  value caml_nox_##name##_update(value ctx, value input, value pos,           \
                                 value len) {                                  \
    prefix##_Update((ctx_type *)Bytes_val(ctx),                                \
                    String_val(input) + Long_val(pos), Long_val(len));         \
    return Val_unit;                                                           \
  }                                                                            \
  value caml_nox_##name##_final(value ctx, value out) {                        \
    prefix##_Final(Bytes_val(out), (ctx_type *)Bytes_val(ctx));                \
    return Val_unit;                                                           \
  }

INCREMENTAL(md5, MD5_CTX, MD5)
INCREMENTAL(sha1, SHA_CTX, SHA1)
INCREMENTAL(sha256, SHA256_CTX, SHA256)
INCREMENTAL(sha512, SHA512_CTX, SHA512)
