(** Strictly positive instrument price.

    {b Representation Invariant (RI):} [Decimal.sign (to_decimal p) = Positive].

    {b Abstraction Function (AF):} [p] denotes a strictly positive quote currency
    price per unit of base asset.

    {b Algebraic Laws:}
    - [of_decimal d = Ok p] iff [Decimal.sign d = Positive] *)

type t

type error =
  | Non_positive_price of { decimal : Decimal.t }
  | Decimal_error of Decimal.error

val of_decimal : Decimal.t -> (t, error) result
val of_string : string -> (t, error) result
val to_decimal : t -> Decimal.t
val to_string : t -> string

val round_for_market :
  is_spot:bool -> sz_decimals:int -> t -> (t, error) result
(** [round_for_market ~is_spot ~sz_decimals p] rounds [p] to 5 significant
    figures and at most [(if is_spot then 8 else 6) - sz_decimals] decimals,
    matching Hyperliquid tick-size rules. *)

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
