(** Target Hyperliquid execution environment.

    {b Representation Invariant (RI):} Closed enumeration of supported Hyperliquid
    clusters.

    {b Abstraction Function (AF):} Denotes the logical network cluster
    (Mainnet production, Testnet staging, or Local node).

    {b Algebraic Laws:}
    - Exhaustive over the three supported environments
    - [of_string (to_string env) = Some env] *)

type t =
  | Mainnet
  | Testnet
  | Local

val of_string : string -> t option
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
