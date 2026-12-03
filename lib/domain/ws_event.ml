type trade_event =
  { coin : Coin.t
  ; side : Side.t
  ; price : Price.t
  ; size : Size.t
  ; time : Timestamp_ms.t
  ; hash : string
  }

type t =
  | Pong
  | Connection_established
  | Subscription_response of { channel : string }
  | All_mids of (Coin.t * Price.t) list
  | L2_book of Market_data.l2_book
  | Bbo of
      { coin : Coin.t
      ; time : Timestamp_ms.t
      ; best_bid : Market_data.l2_level option
      ; best_ask : Market_data.l2_level option
      }
  | Trades of trade_event list
  | User_fills of
      { user : Hl_crypto.Address.t
      ; is_snapshot : bool
      ; fills : Market_data.fill list
      }
  | Channel_payload of
      { channel : string
      ; summary : string
      }

let pp fmt = function
  | Pong -> Stdlib.Format.pp_print_string fmt "Pong"
  | Connection_established ->
    Stdlib.Format.pp_print_string fmt "Connection_established"
  | Subscription_response { channel } ->
    Stdlib.Format.fprintf fmt "SubscriptionResponse(%s)" channel
  | All_mids mids ->
    Stdlib.Format.fprintf fmt "AllMids(%d coins)" (Core.List.length mids)
  | L2_book book ->
    Stdlib.Format.fprintf
      fmt
      "L2Book(%a, bids=%d, asks=%d)"
      Coin.pp
      book.Market_data.coin
      (Core.List.length book.Market_data.bids)
      (Core.List.length book.Market_data.asks)
  | Bbo { coin; _ } -> Stdlib.Format.fprintf fmt "Bbo(%a)" Coin.pp coin
  | Trades ts ->
    Stdlib.Format.fprintf fmt "Trades(%d)" (Core.List.length ts)
  | User_fills { user; fills; _ } ->
    Stdlib.Format.fprintf
      fmt
      "UserFills(%a, %d)"
      Hl_crypto.Address.pp
      user
      (Core.List.length fills)
  | Channel_payload { channel; summary } ->
    Stdlib.Format.fprintf fmt "Channel(%s: %s)" channel summary
;;
