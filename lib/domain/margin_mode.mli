(** Futures position margin mode.

    {b Representation Invariant (RI):} Closed sum [Cross | Isolated].

    {b Abstraction Function (AF):} [Cross] shares collateral across all cross
    positions; [Isolated] ring-fences margin to a single position. *)

type t =
  | Cross
  | Isolated

val is_cross : t -> bool
val of_is_cross : bool -> t
val of_string : string -> t option
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
