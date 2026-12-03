(** Validated pure order placement intent and slippage price deduction.

    {b Representation Invariant (RI):} Carries a valid [Coin.t], [Side.t],
    strictly positive [Size.t], strictly positive [Price.t], [Order_kind.t],
    explicit [Reduce_only.t], and optional [Cloid.t].

    {b Abstraction Function (AF):} Represents a syntactically and semantically
    valid order ready to be encoded for exchange submission or simulated in
    domain transitions. *)

type t =
  { coin : Coin.t
  ; side : Side.t
  ; size : Size.t
  ; limit_price : Price.t
  ; order_kind : Order_kind.t
  ; reduce_only : Reduce_only.t
  ; cloid : Cloid.t option
  }

type error =
  | Negative_slippage of { slippage : Decimal.t }
  | Slippage_ge_one_for_sell of { slippage : Decimal.t }
  | Price_error of Price.error

val create :
  coin:Coin.t ->
  side:Side.t ->
  size:Size.t ->
  limit_price:Price.t ->
  order_kind:Order_kind.t ->
  reduce_only:Reduce_only.t ->
  cloid:Cloid.t option ->
  t

val slippage_limit_price :
  asset:Asset_spec.t ->
  side:Side.t ->
  slippage:Decimal.t ->
  reference_price:Price.t ->
  (Price.t, error) result
(** [slippage_limit_price ~asset ~side ~slippage ~reference_price] computes the
    aggressive IOC limit price: [reference_price * (1 + slippage)] for [Buy]
    or [reference_price * (1 - slippage)] for [Sell], rounded to 5 significant
    figures and [(if is_spot then 8 else 6) - sz_decimals] decimal places. *)

val notional_value : t -> Decimal.t
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
