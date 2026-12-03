(** Pure domain types for market snapshots, account state, fills, and orders.

    {b Representation Invariant (RI):} Product and sum types over validated
    domain primitives ([Coin.t], [Price.t], [Size.t], [Usd_amount.t], [Side.t],
    [Timestamp_ms.t]).

    {b Abstraction Function (AF):} Represents exchange market state and user
    clearinghouse state decoupled from any wire JSON schema. *)

type l2_level =
  { price : Price.t
  ; size : Size.t
  ; order_count : int
  }

type l2_book =
  { coin : Coin.t
  ; time : Timestamp_ms.t
  ; bids : l2_level list
  ; asks : l2_level list
  }

type candle =
  { coin : Coin.t
  ; interval : Candle_interval.t
  ; open_time : Timestamp_ms.t
  ; close_time : Timestamp_ms.t
  ; open_px : Price.t
  ; high_px : Price.t
  ; low_px : Price.t
  ; close_px : Price.t
  ; volume : Decimal.t
  ; trades : int
  }

type open_order =
  { coin : Coin.t
  ; oid : int64
  ; side : Side.t
  ; limit_price : Price.t
  ; size : Size.t
  ; timestamp : Timestamp_ms.t
  ; cloid : Cloid.t option
  }

type fill =
  { coin : Coin.t
  ; price : Price.t
  ; size : Size.t
  ; side : Side.t
  ; time : Timestamp_ms.t
  ; start_position : Signed_size.t
  ; dir : string
  ; closed_pnl : Usd_amount.t
  ; oid : int64
  ; fee : Usd_amount.t
  ; fee_token : string
  ; crossed : bool
  }

type margin_summary =
  { account_value : Usd_amount.t
  ; total_margin_used : Usd_amount.Non_negative.t
  ; total_notional_pos : Usd_amount.Non_negative.t
  ; total_raw_usd : Usd_amount.t
  }

type clearinghouse_state =
  { margin_summary : margin_summary
  ; cross_margin_summary : margin_summary
  ; withdrawable : Usd_amount.Non_negative.t
  ; positions : Position.t list
  }

type rate_limit =
  { cum_volume : Decimal.t
  ; n_requests_used : int64
  ; n_requests_cap : int64
  }

val best_bid : l2_book -> l2_level option
val best_ask : l2_book -> l2_level option
val spread : l2_book -> Decimal.t option
val total_unrealized_pnl : mark_prices:(Coin.t -> Price.t option) -> clearinghouse_state -> Usd_amount.t
