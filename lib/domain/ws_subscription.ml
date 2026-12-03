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

let identifier = function
  | All_mids -> "allMids"
  | Bbo { coin } -> "bbo:" ^ Core.String.lowercase (Coin.to_string coin)
  | L2_book { coin } -> "l2Book:" ^ Core.String.lowercase (Coin.to_string coin)
  | Trades { coin } -> "trades:" ^ Core.String.lowercase (Coin.to_string coin)
  | Candle { coin; interval } ->
    "candle:"
    ^ Core.String.lowercase (Coin.to_string coin)
    ^ ","
    ^ Candle_interval.to_string interval
  | User_events _ -> "userEvents"
  | User_fills { user } -> "userFills:" ^ Hl_crypto.Address.to_lower_hex user
  | Order_updates _ -> "orderUpdates"
  | User_fundings { user } -> "userFundings:" ^ Hl_crypto.Address.to_lower_hex user
  | User_non_funding_ledger_updates { user } ->
    "userNonFundingLedgerUpdates:" ^ Hl_crypto.Address.to_lower_hex user
  | Web_data2 { user } -> "webData2:" ^ Hl_crypto.Address.to_lower_hex user
  | Active_asset_ctx { coin } ->
    "activeAssetCtx:" ^ Core.String.lowercase (Coin.to_string coin)
  | Active_asset_data { user; coin } ->
    "activeAssetData:"
    ^ Core.String.lowercase (Coin.to_string coin)
    ^ ","
    ^ Hl_crypto.Address.to_lower_hex user
;;

let equal a b = Core.String.equal (identifier a) (identifier b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (identifier t)
