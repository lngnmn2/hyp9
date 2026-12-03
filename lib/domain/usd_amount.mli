(** Exact USD margin / PnL / transfer amount.

    {b Representation Invariant (RI):} [t] wraps an exact base-10 [Decimal.t]
    in USD units; [Non_negative.t] additionally enforces [Decimal.sign d <> Negative].

    {b Abstraction Function (AF):} [t] denotes a USD monetary value; [micro_usd]
    denotes {m 10^{-6}} USD integer units.

    {b Algebraic Laws:}
    - [(t, add, zero)] is an abelian group *)

type t

type error =
  | Decimal_error of Decimal.error
  | Negative_amount of { amount : Decimal.t }

module Non_negative : sig
  type usd := t
  type t

  val zero : t
  val of_usd : usd -> (t, error) result
  val of_string : string -> (t, error) result
  val to_usd : t -> usd
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Stdlib.Format.formatter -> t -> unit
end

val zero : t
val of_decimal : Decimal.t -> t
val of_string : string -> (t, error) result
val to_decimal : t -> Decimal.t
val to_string : t -> string
val to_micro_usd : t -> (int64, error) result
val add : t -> t -> t
val sub : t -> t -> t
val neg : t -> t
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
