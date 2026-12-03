(** Pure EIP-712 structured typed data hashing (without ambient side effects).

    {b Representation Invariant (RI):} Supports all Solidity primitive field
    types used by Hyperliquid L1 and user-signed actions ([string], [bytes32],
    [address], [uint256], [uint64], [bool]).

    {b Abstraction Function (AF):} Implements:
    {m \text{digest} = \text{keccak256}(\texttt{0x1901} \parallel \text{domainSeparator} \parallel \text{hashStruct}(\text{primaryType}, \text{message}))}

    {b Algebraic Laws:}
    - Pure and deterministic over [domain], [primary_type], and [fields] *)

type field_type =
  | T_string
  | T_bytes32
  | T_address
  | T_uint256
  | T_uint64
  | T_bool

type field_value =
  | V_string of string
  | V_bytes32 of Hl_crypto.Bytes32.t
  | V_address of Hl_crypto.Address.t
  | V_uint256 of Z.t
  | V_uint64 of int64
  | V_bool of bool

type typed_field =
  { name : string
  ; field_type : field_type
  ; value : field_value
  }

type domain =
  { name : string
  ; version : string
  ; chain_id : Z.t
  ; verifying_contract : Hl_crypto.Address.t
  }

type error =
  | Field_type_mismatch of { field_name : string }
  | Negative_unsigned_int of { field_name : string }
  | Keccak_error of Hl_crypto.Keccak.error

val encode_type : primary_type:string -> typed_field list -> string

val signing_digest :
  domain:domain ->
  primary_type:string ->
  fields:typed_field list ->
  (Hl_crypto.Bytes32.t, error) result

val pp_error : Stdlib.Format.formatter -> error -> unit
