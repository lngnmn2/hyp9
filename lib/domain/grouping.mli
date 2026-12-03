(** Multi-order batch grouping policy (independent vs linked TP/SL).

    {b Representation Invariant (RI):} Closed sum of Hyperliquid order grouping
    modes, with non-negative priority integer in [Priority].

    {b Abstraction Function (AF):} Specifies whether a batch of orders executes
    independently ([Na]) or forms a linked take-profit/stop-loss group. *)

type t =
  | Na
  | Normal_tpsl
  | Position_tpsl
  | Priority of int

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
