(** Fixed-width 32-byte immutable sequence (hashes, scalar keys, EIP-712 fields).

    {b Representation Invariant (RI):} Every [t] has [String.length (to_raw t) = 32].

    {b Abstraction Function (AF):} [t] represents an element of the 256-bit
    byte-string space {m \{0..255\}^{32}} in big-endian byte order.

    {b Algebraic Laws:}
    - [of_raw (to_raw t) = Ok t]
    - [of_hex (to_hex t) = Ok t]
    - [of_hex ("0x" ^ to_hex t) = Ok t]
    - [equal a b] iff [String.equal (to_raw a) (to_raw b)] *)

type t

type error =
  | Invalid_byte_length of { expected : int; actual : int }
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }

val zero : t
(** The 32-byte all-zero value. *)

val of_raw : string -> (t, error) result
(** [of_raw bytes] constructs [t] iff [String.length bytes = 32]. *)

val of_hex : string -> (t, error) result
(** [of_hex s] parses 64 hex characters (with optional [0x]/[0X] prefix). *)

val to_raw : t -> string
(** [to_raw t] returns the exact 32-byte binary string. *)

val to_hex : t -> string
(** [to_hex t] returns 64 lowercase hexadecimal characters without [0x]. *)

val to_0x_hex : t -> string
(** [to_0x_hex t] returns ["0x" ^ to_hex t]. *)

val to_minimal_0x_hex : t -> string
(** [to_minimal_0x_hex t] formats [t] as an unsigned big-endian integer in
    minimal lowercase hex with [0x] prefix (matching [eth_utils.to_hex]),
    e.g. [0x0] for all-zero and [0xabc...] with leading zero nibbles stripped. *)

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
