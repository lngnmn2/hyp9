(** Recoverable ECDSA secp256k1 signature in Ethereum [(r, s, v)] form.

    {b Representation Invariant (RI):} Every [t] holds 32-byte [r], 32-byte [s],
    and a valid recovery id [Rec_0 | Rec_1 | Rec_2 | Rec_3] (corresponding to
    Ethereum [v] in [27..30], typically [27] or [28]).

    {b Abstraction Function (AF):} [t] represents an ECDSA signature over
    secp256k1 supporting public key / address recovery.

    {b Algebraic Laws:}
    - [let Ok sig_ = sign key digest in recover_address ~digest sig_ = Ok (to_address key)]
    - Deterministic under RFC 6979: [sign key digest = sign key digest] *)

module Recovery_id : sig
  type t =
    | Rec_0
    | Rec_1
    | Rec_2
    | Rec_3

  val of_recid : int -> t option
  val of_v : int -> t option
  val to_recid : t -> int
  val to_v : t -> int
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Stdlib.Format.formatter -> t -> unit
end

type t

type error =
  | Private_key_error of Private_key.error
  | Invalid_compact_length of { actual : int }
  | Invalid_recovery_id of { recid : int }
  | Invalid_v_value of { v : int }
  | Invalid_r_or_s of Bytes32.error
  | Recovery_failed
  | Address_error of Address.error

val of_r_s_v : r:Bytes32.t -> s:Bytes32.t -> v:int -> (t, error) result
(** [of_r_s_v ~r ~s ~v] constructs a signature from components with [v] in
    [27..30] (or legacy recovery id [0..1] normalized via [of_r_s_recid]). *)

val of_r_s_recid :
  r:Bytes32.t -> s:Bytes32.t -> recovery_id:Recovery_id.t -> t

val sign : Private_key.t -> Bytes32.t -> (t, error) result
(** [sign key digest] produces a deterministic recoverable secp256k1 signature
    using RFC 6979. *)

val recover_address : digest:Bytes32.t -> t -> (Address.t, error) result
(** [recover_address ~digest sig_] recovers the signer's Ethereum address. *)

val r : t -> Bytes32.t
val s : t -> Bytes32.t
val recovery_id : t -> Recovery_id.t
val v_int : t -> int
val r_minimal_0x_hex : t -> string
val s_minimal_0x_hex : t -> string
val r_0x_hex : t -> string
val s_0x_hex : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
