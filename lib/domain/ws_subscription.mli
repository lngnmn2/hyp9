(** Algebraic model of Hyperliquid WebSocket subscription channels.

    {b Representation Invariant (RI):} Closed sum of supported market-data and
    user-event WebSocket subscriptions.

    {b Abstraction Function (AF):} Maps each variant to a unique channel
    identifier string matching Hyperliquid's [websocket_manager.py]. *)

type t =
  | All_mids
  | Bbo of { coin : Coin.t }
  | L2_book of { coin : Coin.t }
  | Trades of { coin : Coin.t }
  | Candle of
      { coin : Coin.t
      ; interval : Candle_interval.t
      }
  | User_events of { user : Hl_crypto.Address.t }
  | User_fills of { user : Hl_crypto.Address.t }
  | Order_updates of { user : Hl_crypto.Address.t }
  | User_fundings of { user : Hl_crypto.Address.t }
  | User_non_funding_ledger_updates of { user : Hl_crypto.Address.t }
  | Web_data2 of { user : Hl_crypto.Address.t }
  | Active_asset_ctx of { coin : Coin.t }
  | Active_asset_data of
      { user : Hl_crypto.Address.t
      ; coin : Coin.t
      }

val identifier : t -> string
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
