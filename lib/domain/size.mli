(** Strictly positive asset order or position magnitude.

    {b Representation Invariant (RI):} [Decimal.sign (to_decimal s) = Positive].

    {b Abstraction Function (AF):} [s] represents a strictly positive quantity
    of base asset contracts or tokens.

    {b Algebraic Laws:}
    - [of_decimal d = Ok s] iff [Decimal.sign d = Positive] *)

type t

type error =
  | Non_positive_size of { decimal : Decimal.t }
  | Decimal_error of Decimal.error

val of_decimal : Decimal.t -> (t, error) result
val of_string : string -> (t, error) result
val to_decimal : t -> Decimal.t
val to_string : t -> string
val add : t -> t -> t
val sub : t -> t -> (t, error) result
val notional : price:Price.t -> t -> Decimal.t
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
