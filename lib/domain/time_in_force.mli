(** Order time-in-force execution policy for limit orders.

    {b Representation Invariant (RI):} Closed enumeration [Gtc | Ioc | Alo].

    {b Abstraction Function (AF):}
    - [Gtc]: Good-Til-Cancelled (rests on book until filled or cancelled)
    - [Ioc]: Immediate-Or-Cancel (fills immediately, cancels remainder)
    - [Alo]: Add-Liquidity-Only / Post-Only (rejected if it would cross) *)

type t =
  | Gtc
  | Ioc
  | Alo

val of_string : string -> t option
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
