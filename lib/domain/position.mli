(** Pure mathematical model of a leveraged perpetual futures position.

    {b Representation Invariant (RI):} Either [Flat] (zero exposure) or [Open]
    with strictly positive [size], [entry_price], and [leverage].

    {b Abstraction Function (AF):} Represents a trader's current directional
    exposure on one perpetual market together with exact valuation formulas:
    - Notional: {m Q \cdot P_{\text{mark}}}
    - Initial Margin: {m \text{Notional} / L}
    - Unrealized PnL: {m \text{szi} \cdot (P_{\text{mark}} - P_{\text{entry}})}
    - Pure [apply_fill] state transition computing realized PnL and new average
      entry price across same-side increases, partial closes, full closes, and
      position flips.

    {b Algebraic Laws:}
    - [unrealized_pnl ~mark_price (Flat _) = Usd_amount.zero]
    - Opening then immediately closing at the same price yields zero realized PnL
      and returns [Flat]. *)

type open_position =
  { coin : Coin.t
  ; side : Side.t
  ; size : Size.t
  ; entry_price : Price.t
  ; leverage : Leverage.position_leverage
  ; margin_used : Usd_amount.Non_negative.t
  ; liquidation_price : Price.t option
  }

type t =
  | Flat of Coin.t
  | Open of open_position

type fill_outcome =
  { next_position : t
  ; realized_pnl : Usd_amount.t
  }

type error =
  | Coin_mismatch of { position_coin : Coin.t; fill_coin : Coin.t }
  | Decimal_error of Decimal.error

val flat : Coin.t -> t
val coin : t -> Coin.t
val signed_size : t -> Signed_size.t
val notional_value : mark_price:Price.t -> t -> Usd_amount.Non_negative.t
val initial_margin_required : mark_price:Price.t -> leverage:Leverage.t -> t -> (Usd_amount.Non_negative.t, error) result
val unrealized_pnl : mark_price:Price.t -> t -> Usd_amount.t
val roe : mark_price:Price.t -> t -> (Decimal.t, error) result

val estimated_liquidation_price :
  maintenance_margin_fraction:Decimal.t -> t -> Price.t option
(** [estimated_liquidation_price ~maintenance_margin_fraction pos] computes the
    approximate isolated liquidation price where remaining equity equals
    maintenance margin. Returns [None] for [Flat] or when equity-adjusted price
    is non-positive. *)

val apply_fill :
  fill_coin:Coin.t ->
  side:Side.t ->
  size:Size.t ->
  price:Price.t ->
  default_leverage:Leverage.t ->
  t ->
  (fill_outcome, error) result
(** Pure position transition function when an execution fill occurs. *)

val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
