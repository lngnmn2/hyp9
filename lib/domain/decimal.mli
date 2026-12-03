(** Exact base-10 decimal arithmetic over arbitrary-precision integers.

    {b Representation Invariant (RI):} Every [t] is represented as
    [(coeff : Z.t, scale : int)] denoting {m \text{coeff} \cdot 10^{-\text{scale}}}
    where:
    - [scale >= 0]
    - if [Z.equal coeff Z.zero], then [scale = 0]
    - if [scale > 0], then [not (Z.equal (Z.rem coeff (Z.of_int 10)) Z.zero)]

    {b Abstraction Function (AF):} [t] represents the exact rational number
    {m \text{coeff} / 10^{\text{scale}} \in \mathbb{Q}}.

    {b Algebraic Laws:}
    - [(t, add, zero)] is a commutative monoid
    - [(t, mul, one)] is a commutative monoid
    - [mul] distributes over [add]
    - [of_string (to_string t) = Ok t] *)

type t

type sign =
  | Negative
  | Zero
  | Positive

type error =
  | Empty_input
  | Invalid_decimal_syntax of { raw : string }
  | Negative_scale of { scale : int }
  | Division_by_zero
  | Inexact_rounding of { raw : string }
  | Int64_overflow of { raw : string }

val zero : t
val one : t
val of_int : int -> t
val of_int64 : int64 -> t
val of_string : string -> (t, error) result
val to_string : t -> string

val to_wire_string : t -> (string, error) result
(** [to_wire_string t] formats [t] to at most 8 fractional digits with
    trailing zeros stripped, matching Hyperliquid's [float_to_wire]. Fails with
    [Inexact_rounding] if [t] has non-zero digits beyond 8 decimal places. *)

val to_scaled_int64 : scale:int -> t -> (int64, error) result
(** [to_scaled_int64 ~scale t] multiplies [t] by {m 10^{\text{scale}}} and
    converts to [int64] iff exact (e.g., [scale:6] for Hyperliquid micro-USD
    [ntli]). *)

val sign : t -> sign
val neg : t -> t
val abs : t -> t
val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t
val div_round : scale:int -> t -> t -> (t, error) result
val round_decimals : decimals:int -> t -> (t, error) result
val round_sig_figs : sig_figs:int -> t -> (t, error) result
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
