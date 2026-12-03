(** Validated futures leverage factor and position margin setting.

    {b Representation Invariant (RI):} [1 <= to_int l <= 200] (and bounded by
    [max_leverage] when checked against an asset specification).

    {b Abstraction Function (AF):} [l] is an integer leverage multiplier {m L \ge 1}.
    [position_leverage] captures either [Cross] or [Isolated] margin with its
    ring-fenced [raw_usd]. *)

type t

type error =
  | Non_positive_leverage of { value : int }
  | Exceeds_max_leverage of { value : int; max_leverage : int }

type position_leverage =
  | Cross of t
  | Isolated of
      { leverage : t
      ; raw_usd : Usd_amount.t
      }

val of_int : ?max_leverage:int -> int -> (t, error) result
val to_int : t -> int
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val equal_position_leverage : position_leverage -> position_leverage -> bool
val pp_position_leverage : Stdlib.Format.formatter -> position_leverage -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
