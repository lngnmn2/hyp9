(** Supported candlestick aggregation intervals.

    {b Representation Invariant (RI):} Closed enumeration of Hyperliquid
    OHLCV intervals.

    {b Abstraction Function (AF):} Maps each variant to its canonical interval
    duration label ([1m], [1h], [1d], etc.). *)

type t =
  | M1
  | M3
  | M5
  | M15
  | M30
  | H1
  | H2
  | H4
  | H8
  | H12
  | D1
  | D3
  | W1
  | Month1

val of_string : string -> t option
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
