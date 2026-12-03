(** Instrument specification in Hyperliquid's perp or spot universe.

    {b Representation Invariant (RI):} [0 <= sz_decimals <= 8],
    [max_leverage] is [Some lev] with [lev >= 1] for perpetuals, and [margin_policy]
    is an explicit variant [Cross_and_isolated | Isolated_only].

    {b Abstraction Function (AF):} Defines tick/lot precision, leverage cap,
    and canonical asset index for a tradeable market. *)

type margin_policy =
  | Cross_and_isolated
  | Isolated_only

type t

type error =
  | Invalid_sz_decimals of { sz_decimals : int }
  | Invalid_leverage of Leverage.error

val create :
  coin:Coin.t ->
  index:Asset_index.t ->
  sz_decimals:int ->
  max_leverage:Leverage.t option ->
  margin_policy:margin_policy ->
  (t, error) result

val coin : t -> Coin.t
val index : t -> Asset_index.t
val sz_decimals : t -> int
val max_leverage : t -> Leverage.t option
val margin_policy : t -> margin_policy
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
