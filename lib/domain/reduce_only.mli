(** Explicit reduce-only constraint on an order (forbidding naked booleans).

    {b Representation Invariant (RI):} Closed 2-variant sum
    [Reduce_only | Allow_increase].

    {b Abstraction Function (AF):} [Reduce_only] requires that fills may only
    decrease absolute position exposure; [Allow_increase] permits opening or
    adding to a position. *)

type t =
  | Reduce_only
  | Allow_increase

val to_bool : t -> bool
val of_bool : bool -> t
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
