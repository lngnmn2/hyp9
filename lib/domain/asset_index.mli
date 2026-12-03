(** Exchange asset index partitioning perpetuals, spot markets, and builder perp DEXs.

    {b Representation Invariant (RI):} Every [t] encodes a valid non-negative
    asset index:
    - [Perp i] has [0 <= i < 10_000]
    - [Spot i] has [0 <= i < 100_000] (maps to [10_000 + i])
    - [Builder_perp { dex_offset; local_index }] has [dex_offset >= 110_000] and
      [0 <= local_index < 10_000]

    {b Abstraction Function (AF):} Maps each market universe entry to its integer
    asset identifier.

    {b Algebraic Laws:}
    - [of_int (to_int a) = Ok a] *)

type t = private
  | Perp of int
  | Spot of int
  | Builder_perp of
      { dex_offset : int
      ; local_index : int
      }

type error =
  | Negative_asset_index of { index : int }
  | Invalid_spot_index of { index : int }
  | Invalid_builder_offset of { dex_offset : int; local_index : int }

val of_int : int -> (t, error) result
val to_int : t -> int
val is_spot : t -> bool
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
