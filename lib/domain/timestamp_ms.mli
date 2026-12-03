(** Non-negative UTC timestamp / nonce in milliseconds since Unix epoch.

    {b Representation Invariant (RI):} [to_int64 t >= 0L].

    {b Abstraction Function (AF):} [t] denotes an instant in milliseconds since
    1970-01-01T00:00:00Z.

    {b Algebraic Laws:}
    - [of_int64 (to_int64 t) = Ok t] *)

type t

type error =
  | Negative_timestamp of { value : int64 }

val of_int64 : int64 -> (t, error) result
val to_int64 : t -> int64
val add_ms : t -> int64 -> (t, error) result
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
