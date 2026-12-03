(** Optional third-party builder fee attached to an order action.

    {b Representation Invariant (RI):} [0 <= tenths_of_bps t <= 10_000]
    (non-negative fee expressed in tenths of a basis point, e.g. 10 = 1 bps).

    {b Abstraction Function (AF):} Authorizes fee routing to [builder t] at
    rate [tenths_of_bps t * 0.1] bps. *)

type t

type error =
  | Negative_fee of { tenths_of_bps : int }
  | Excessive_fee of { tenths_of_bps : int }

val create : builder:Hl_crypto.Address.t -> tenths_of_bps:int -> (t, error) result
val builder : t -> Hl_crypto.Address.t
val tenths_of_bps : t -> int
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
