(** Canonical wire value representation shared between Msgpack hashing and
    JSON transport encoding.

    {b Representation Invariant (RI):} Ordered key-value maps preserve exact
    field insertion order, matching Python [dict] ordering for deterministic
    Hyperliquid [action_hash] computation.

    {b Abstraction Function (AF):} Maps each wire value identically to a
    [Msgpck.t] binary encoding and a [Yojson.Safe.t] JSON value.

    {b Algebraic Laws:}
    - Field ordering is preserved in [to_msgpack] and [to_yojson]. *)

type t =
  | Nil
  | Bool of bool
  | Int of int64
  | String of string
  | List of t list
  | Map of (string * t) list

val to_msgpack : t -> Msgpck.t
val pack_bytes : t -> string
val to_yojson : t -> Yojson.Safe.t
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
