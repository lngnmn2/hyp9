#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <fcntl.h>
#include <openssl/evp.h>
#include <pthread.h>
#include <secp256k1.h>
#include <secp256k1_recovery.h>
#include <stdint.h>
#include <string.h>
#include <unistd.h>

static secp256k1_context *g_secp256k1_ctx = NULL;
static pthread_once_t g_secp256k1_once = PTHREAD_ONCE_INIT;

static void init_secp256k1_ctx(void) {
  secp256k1_context *ctx = secp256k1_context_create(
      SECP256K1_CONTEXT_SIGN | SECP256K1_CONTEXT_VERIFY);
  if (ctx != NULL) {
    unsigned char seed[32];
    int fd = open("/dev/urandom", O_RDONLY);
    if (fd >= 0) {
      ssize_t n = read(fd, seed, sizeof(seed));
      close(fd);
      if (n == (ssize_t)sizeof(seed)) {
        if (secp256k1_context_randomize(ctx, seed) != 1) {
          secp256k1_context_destroy(ctx);
          ctx = NULL;
        }
      }
      explicit_bzero(seed, sizeof(seed));
    }
    g_secp256k1_ctx = ctx;
  }
}

static const secp256k1_context *get_secp256k1_ctx(void) {
  pthread_once(&g_secp256k1_once, init_secp256k1_ctx);
  return g_secp256k1_ctx;
}

static value alloc_some(value v) {
  CAMLparam1(v);
  CAMLlocal1(res);
  res = caml_alloc(1, 0);
  Store_field(res, 0, v);
  CAMLreturn(res);
}

static value digest_with_evp(value v_input, const char *alg_name) {
  CAMLparam1(v_input);
  CAMLlocal1(v_out);

  const unsigned char *in_ptr = (const unsigned char *)String_val(v_input);
  size_t in_len = caml_string_length(v_input);

  EVP_MD *md = EVP_MD_fetch(NULL, alg_name, NULL);
  if (md == NULL) {
    CAMLreturn(Val_int(0));
  }

  EVP_MD_CTX *ctx = EVP_MD_CTX_new();
  if (ctx == NULL) {
    EVP_MD_free(md);
    CAMLreturn(Val_int(0));
  }

  unsigned char out[EVP_MAX_MD_SIZE];
  unsigned int out_len = 0;
  int ok = EVP_DigestInit_ex(ctx, md, NULL) == 1 &&
           EVP_DigestUpdate(ctx, in_ptr, in_len) == 1 &&
           EVP_DigestFinal_ex(ctx, out, &out_len) == 1 &&
           out_len == 32;

  EVP_MD_CTX_free(ctx);
  EVP_MD_free(md);

  if (!ok) {
    CAMLreturn(Val_int(0));
  }

  v_out = caml_alloc_initialized_string(32, (const char *)out);
  CAMLreturn(alloc_some(v_out));
}

CAMLprim value caml_hl_keccak256(value v_input) {
  return digest_with_evp(v_input, "KECCAK-256");
}

CAMLprim value caml_hl_sha256(value v_input) {
  return digest_with_evp(v_input, "SHA2-256");
}

CAMLprim value caml_hl_secp256k1_seckey_verify(value v_seckey) {
  CAMLparam1(v_seckey);
  const secp256k1_context *ctx = get_secp256k1_ctx();
  if (ctx == NULL || caml_string_length(v_seckey) != 32) {
    CAMLreturn(Val_false);
  }
  const unsigned char *seckey = (const unsigned char *)String_val(v_seckey);
  int ok = secp256k1_ec_seckey_verify(ctx, seckey);
  CAMLreturn(Val_bool(ok == 1));
}

CAMLprim value caml_hl_secp256k1_pubkey_uncompressed(value v_seckey) {
  CAMLparam1(v_seckey);
  CAMLlocal1(v_out);

  const secp256k1_context *ctx = get_secp256k1_ctx();
  if (ctx == NULL || caml_string_length(v_seckey) != 32) {
    CAMLreturn(Val_int(0));
  }

  const unsigned char *seckey = (const unsigned char *)String_val(v_seckey);
  secp256k1_pubkey pubkey;
  if (secp256k1_ec_pubkey_create(ctx, &pubkey, seckey) != 1) {
    CAMLreturn(Val_int(0));
  }

  unsigned char serialized[65];
  size_t out_len = sizeof(serialized);
  if (secp256k1_ec_pubkey_serialize(ctx, serialized, &out_len, &pubkey,
                                    SECP256K1_EC_UNCOMPRESSED) != 1 ||
      out_len != 65) {
    CAMLreturn(Val_int(0));
  }

  v_out = caml_alloc_initialized_string(65, (const char *)serialized);
  CAMLreturn(alloc_some(v_out));
}

CAMLprim value caml_hl_secp256k1_sign_recoverable(value v_digest,
                                                  value v_seckey) {
  CAMLparam2(v_digest, v_seckey);
  CAMLlocal2(v_compact, v_pair);

  const secp256k1_context *ctx = get_secp256k1_ctx();
  if (ctx == NULL || caml_string_length(v_digest) != 32 ||
      caml_string_length(v_seckey) != 32) {
    CAMLreturn(Val_int(0));
  }

  const unsigned char *digest = (const unsigned char *)String_val(v_digest);
  const unsigned char *seckey = (const unsigned char *)String_val(v_seckey);

  secp256k1_ecdsa_recoverable_signature sig;
  if (secp256k1_ecdsa_sign_recoverable(ctx, &sig, digest, seckey, NULL, NULL) !=
      1) {
    CAMLreturn(Val_int(0));
  }

  unsigned char compact[64];
  int recid = 0;
  if (secp256k1_ecdsa_recoverable_signature_serialize_compact(
          ctx, compact, &recid, &sig) != 1) {
    CAMLreturn(Val_int(0));
  }

  v_compact = caml_alloc_initialized_string(64, (const char *)compact);
  v_pair = caml_alloc_tuple(2);
  Store_field(v_pair, 0, v_compact);
  Store_field(v_pair, 1, Val_int(recid));
  CAMLreturn(alloc_some(v_pair));
}

CAMLprim value caml_hl_secp256k1_recover_uncompressed(value v_digest,
                                                      value v_compact,
                                                      value v_recid) {
  CAMLparam3(v_digest, v_compact, v_recid);
  CAMLlocal1(v_out);

  const secp256k1_context *ctx = get_secp256k1_ctx();
  int recid = Int_val(v_recid);
  if (ctx == NULL || caml_string_length(v_digest) != 32 ||
      caml_string_length(v_compact) != 64 || recid < 0 || recid > 3) {
    CAMLreturn(Val_int(0));
  }

  const unsigned char *digest = (const unsigned char *)String_val(v_digest);
  const unsigned char *compact = (const unsigned char *)String_val(v_compact);

  secp256k1_ecdsa_recoverable_signature sig;
  if (secp256k1_ecdsa_recoverable_signature_parse_compact(ctx, &sig, compact,
                                                          recid) != 1) {
    CAMLreturn(Val_int(0));
  }

  secp256k1_pubkey pubkey;
  if (secp256k1_ecdsa_recover(ctx, &pubkey, &sig, digest) != 1) {
    CAMLreturn(Val_int(0));
  }

  unsigned char serialized[65];
  size_t out_len = sizeof(serialized);
  if (secp256k1_ec_pubkey_serialize(ctx, serialized, &out_len, &pubkey,
                                    SECP256K1_EC_UNCOMPRESSED) != 1 ||
      out_len != 65) {
    CAMLreturn(Val_int(0));
  }

  v_out = caml_alloc_initialized_string(65, (const char *)serialized);
  CAMLreturn(alloc_some(v_out));
}
