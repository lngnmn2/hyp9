(** Hyperliquid L1 and EIP-712 user-signed action serializer & signer.

    {b Representation Invariant (RI):} Every [signed_request] contains the
    exact action wire representation, nonce, EIP-712 signature [(r, s, v)],
    effective [vault_address], optional [expires_after], and complete
    [/exchange] JSON payload matching the official Hyperliquid Python SDK.

    {b Abstraction Function (AF):} Pure encoder & cryptographic signer mapping
    domain [Trading_action.t] values into signed wire requests without
    performing network I/O. *)

type signed_request =
  { action_wire : Msgpack_wire.t
  ; action_hash_opt : Hl_crypto.Bytes32.t option
  ; signing_digest : Hl_crypto.Bytes32.t
  ; signature : Hl_crypto.Signature.t
  ; nonce : Hl_domain.Timestamp_ms.t
  ; vault_address : Hl_crypto.Address.t option
  ; expires_after : Hl_domain.Timestamp_ms.t option
  ; json_payload : Yojson.Safe.t
  }

type error =
  | Universe_error of Hl_domain.Universe.error
  | Decimal_error of Hl_domain.Decimal.error
  | Keccak_error of Hl_crypto.Keccak.error
  | Eip712_error of Eip712.error
  | Signature_error of Hl_crypto.Signature.error

val action_hash :
  action:Msgpack_wire.t ->
  vault_address:Hl_crypto.Address.t option ->
  nonce:Hl_domain.Timestamp_ms.t ->
  expires_after:Hl_domain.Timestamp_ms.t option ->
  (Hl_crypto.Bytes32.t, error) result
(** [action_hash ~action ~vault_address ~nonce ~expires_after] computes
    [keccak256(msgpack(action) || nonce_be8 || vault_flag || expires_flag)]. *)

val l1_signing_digest :
  env:Hl_domain.Chain_environment.t ->
  action_hash:Hl_crypto.Bytes32.t ->
  (Hl_crypto.Bytes32.t, error) result

val sign_action :
  env:Hl_domain.Chain_environment.t ->
  key:Hl_crypto.Private_key.t ->
  universe:Hl_domain.Universe.t ->
  account_scope:Hl_domain.Account_scope.t ->
  nonce:Hl_domain.Timestamp_ms.t ->
  expires_after:Hl_domain.Timestamp_ms.t option ->
  Hl_domain.Trading_action.t ->
  (signed_request, error) result
(** [sign_action] encodes and signs any [Trading_action.t] using either the
    L1 Phantom Agent scheme or the HyperliquidSignTransaction EIP-712 scheme. *)

val recover_l1_signer :
  env:Hl_domain.Chain_environment.t ->
  action:Msgpack_wire.t ->
  vault_address:Hl_crypto.Address.t option ->
  nonce:Hl_domain.Timestamp_ms.t ->
  expires_after:Hl_domain.Timestamp_ms.t option ->
  signature:Hl_crypto.Signature.t ->
  (Hl_crypto.Address.t, error) result

val exchange_response_status :
  Yojson.Safe.t -> (string, string) result

val pp_error : Stdlib.Format.formatter -> error -> unit
