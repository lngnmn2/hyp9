(** Algebraic signed position quantity ([Flat | Long | Short]).

    {b Representation Invariant (RI):} Non-zero positions always carry a strictly
    positive [Size.t]; zero position is uniquely [Flat].

    {b Abstraction Function (AF):} [Flat] maps to [0]; [Long s] maps to [+s];
    [Short s] maps to [-s].

    {b Algebraic Laws:}
    - [of_decimal (to_decimal x) = x]
    - [apply_fill ~side:Sell sz (Long sz) = Flat] *)

type t =
  | Flat
  | Long of Size.t
  | Short of Size.t

val of_decimal : Decimal.t -> t
val to_decimal : t -> Decimal.t
val apply_fill : side:Side.t -> Size.t -> t -> t
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
