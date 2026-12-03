(** Exchange or client-side order reference.

    {b Representation Invariant (RI):} Either a non-negative exchange-assigned
    [Exchange_oid] or a validated [Client_oid].

    {b Abstraction Function (AF):} Identifies a resting or historical order for
    queries, modifications, and cancellations. *)

type t =
  | Exchange_oid of int64
  | Client_oid of Cloid.t

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
