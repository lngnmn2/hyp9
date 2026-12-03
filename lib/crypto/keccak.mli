(** Cryptographic hashing primitives via OpenSSL EVP FFI.

    Pure functional wrapper around OpenSSL [KECCAK-256] and [SHA2-256].
    All FFI buffer allocation and cleanup occur behind this module's
    abstraction barrier.

    {b Algebraic Laws:}
    - Referentially transparent: [hash_keccak256 x = hash_keccak256 x]
    - [hash_keccak256 ""] =
      [c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470] *)

type error =
  | Digest_backend_failure of { algorithm : string }

val hash_keccak256 : string -> (Bytes32.t, error) result
(** [hash_keccak256 data] computes the 32-byte Ethereum Keccak-256 digest of
    [data] using OpenSSL's [KECCAK-256] EVP implementation. *)

val hash_sha256 : string -> (Bytes32.t, error) result
(** [hash_sha256 data] computes the 32-byte SHA-256 digest of [data]. *)

val pp_error : Stdlib.Format.formatter -> error -> unit
