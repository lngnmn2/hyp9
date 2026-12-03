(** Ethereum / Hyperliquid 20-byte account or vault address.

    {b Representation Invariant (RI):} Every [t] holds exactly 20 bytes
    representing a 160-bit address.

    {b Abstraction Function (AF):} [t] represents an EVM account identity
    (the lower 160 bits of the Keccak-256 hash of an uncompressed secp256k1
    public key, or a contract/vault identifier).

    {b Algebraic Laws:}
    - [of_raw (to_raw a) = Ok a]
    - [of_hex (to_lower_hex a) = Ok a]
    - [of_hex (to_checksum_hex a) = Ok a] (when Keccak backend succeeds)
    - [equal a b] iff [String.equal (to_lower_hex a) (to_lower_hex b)] *)

type t

type error =
  | Invalid_byte_length of { expected : int; actual : int }
  | Missing_0x_prefix
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }
  | Invalid_uncompressed_pubkey
  | Checksum_hash_failure of Keccak.error

val zero : t
(** The zero address [0x0000000000000000000000000000000000000000]. *)

val of_raw : string -> (t, error) result
(** [of_raw bytes] constructs an address from exactly 20 raw bytes. *)

val of_hex : string -> (t, error) result
(** [of_hex s] parses a [0x]-prefixed 40-hex-character address (case-insensitive). *)

val of_uncompressed_pubkey : string -> (t, error) result
(** [of_uncompressed_pubkey pub65] derives the address from a 65-byte
    [0x04 || X || Y] secp256k1 public key via Keccak-256. *)

val to_raw : t -> string
(** [to_raw t] returns the exact 20-byte representation. *)

val to_lower_hex : t -> string
(** [to_lower_hex t] returns ["0x"] followed by 40 lowercase hex chars. *)

val to_checksum_hex : t -> (string, error) result
(** [to_checksum_hex t] returns the EIP-55 mixed-case checksummed address. *)

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
