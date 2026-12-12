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
