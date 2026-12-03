(** Order or position direction on the order book.

    {b Representation Invariant (RI):} Closed 2-variant sum type [Buy | Sell].

    {b Abstraction Function (AF):} [Buy] represents a bid / long-increasing side;
    [Sell] represents an ask / short-increasing side.

    {b Algebraic Laws:}
    - [opposite (opposite s) = s] (involution) *)

type t =
  | Buy
  | Sell

val opposite : t -> t
val is_buy : t -> bool
val of_is_buy : bool -> t
val of_string : string -> t option
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
