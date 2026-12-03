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

let best_bid book = Core.List.hd book.bids
let best_ask book = Core.List.hd book.asks

let spread book =
  let open Core.Option.Let_syntax in
  let%bind bid = best_bid book in
  let%map ask = best_ask book in
  Decimal.sub (Price.to_decimal ask.price) (Price.to_decimal bid.price)
;;

let total_unrealized_pnl ~mark_prices state =
  Core.List.fold state.positions ~init:Usd_amount.zero ~f:(fun acc pos ->
    match mark_prices (Position.coin pos) with
    | None -> acc
    | Some mark_px -> Usd_amount.add acc (Position.unrealized_pnl ~mark_price:mark_px pos))
;;
