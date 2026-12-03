(** Secp256k1 private signing key, encapsulated against accidental leakage.

    {b Representation Invariant (RI):} Every [t] holds a 32-byte scalar {m k}
    satisfying {m 1 \le k < n} where {m n} is the secp256k1 group order,
    verified by [libsecp256k1].

    {b Abstraction Function (AF):} [t] represents a signing capability for the
    unique Ethereum address [to_address t]. Raw secret material is never
    exposed by [pp] or observers.

    {b Algebraic Laws:}
    - [of_bytes32 Bytes32.zero] fails with [Invalid_secp256k1_scalar]
    - [recover_address ~digest (sign key digest) = Ok (to_address key)] *)

type t

type error =
  | Hex_parse_error of Bytes32.error
  | Invalid_secp256k1_scalar
  | Pubkey_derivation_failed
  | Address_derivation_failed of Address.error
  | Signing_failed

val of_bytes32 : Bytes32.t -> (t, error) result
(** [of_bytes32 b] validates that [b] is a valid non-zero secp256k1 scalar. *)

val of_hex : string -> (t, error) result
(** [of_hex s] parses a 64-char hex string (optional [0x]) and validates it. *)

val to_address : t -> (Address.t, error) result
(** [to_address t] derives the Ethereum address corresponding to [t]. *)

val sign_compact_recoverable :
  t -> Bytes32.t -> (string * int, error) result
(** [sign_compact_recoverable key digest] computes the deterministic RFC 6979
    64-byte compact ECDSA signature and recovery id [0..3]. *)

val equal : t -> t -> bool
(** Constant-time equality comparison. *)

val pp : Stdlib.Format.formatter -> t -> unit
(** Prints only [<private-key:0x...>], derived address or redacted marker,
    never the secret scalar. *)

val pp_error : Stdlib.Format.formatter -> error -> unit
