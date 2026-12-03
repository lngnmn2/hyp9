type fill_aggregation =
  | Raw_fills
  | Aggregate_by_time

type t =
  | Meta of { dex : string }
  | Meta_and_asset_ctxs
  | Spot_meta
  | Spot_meta_and_asset_ctxs
  | Perp_dexs
  | All_mids of { dex : string }
  | L2_book of { coin : Coin.t }
  | Candles_snapshot of
      { coin : Coin.t
      ; interval : Candle_interval.t
      ; start_time : Timestamp_ms.t
      ; end_time : Timestamp_ms.t
      }
  | Funding_history of
      { coin : Coin.t
      ; start_time : Timestamp_ms.t
      ; end_time : Timestamp_ms.t option
      }
  | Clearinghouse_state of
      { user : Hl_crypto.Address.t
      ; dex : string
      }
  | Spot_clearinghouse_state of { user : Hl_crypto.Address.t }
  | Open_orders of
      { user : Hl_crypto.Address.t
      ; dex : string
      }
  | Frontend_open_orders of
      { user : Hl_crypto.Address.t
      ; dex : string
      }
  | User_fills of { user : Hl_crypto.Address.t }
  | User_fills_by_time of
      { user : Hl_crypto.Address.t
      ; start_time : Timestamp_ms.t
      ; end_time : Timestamp_ms.t option
      ; aggregation : fill_aggregation
      }
  | User_funding of
      { user : Hl_crypto.Address.t
      ; start_time : Timestamp_ms.t
      ; end_time : Timestamp_ms.t option
      }
  | User_fees of { user : Hl_crypto.Address.t }
  | Order_status of
      { user : Hl_crypto.Address.t
      ; order_id : Order_id.t
      }
  | Historical_orders of { user : Hl_crypto.Address.t }
  | User_non_funding_ledger_updates of
      { user : Hl_crypto.Address.t
      ; start_time : Timestamp_ms.t
      ; end_time : Timestamp_ms.t option
      }
  | Portfolio of { user : Hl_crypto.Address.t }
  | User_twap_slice_fills of { user : Hl_crypto.Address.t }
  | User_vault_equities of { user : Hl_crypto.Address.t }
  | User_role of { user : Hl_crypto.Address.t }
  | User_rate_limit of { user : Hl_crypto.Address.t }
  | Delegator_summary of { user : Hl_crypto.Address.t }
  | Delegations of { user : Hl_crypto.Address.t }
  | Delegator_rewards of { user : Hl_crypto.Address.t }
  | Delegator_history of { user : Hl_crypto.Address.t }
  | Referral of { user : Hl_crypto.Address.t }
  | Sub_accounts of { user : Hl_crypto.Address.t }
  | Extra_agents of { user : Hl_crypto.Address.t }
  | User_dex_abstraction_state of { user : Hl_crypto.Address.t }
  | User_abstraction_state of { user : Hl_crypto.Address.t }

let pp fmt = function
  | Meta { dex } -> Stdlib.Format.fprintf fmt "Meta(%S)" dex
  | Meta_and_asset_ctxs -> Stdlib.Format.pp_print_string fmt "Meta_and_asset_ctxs"
  | Spot_meta -> Stdlib.Format.pp_print_string fmt "Spot_meta"
  | Spot_meta_and_asset_ctxs ->
    Stdlib.Format.pp_print_string fmt "Spot_meta_and_asset_ctxs"
  | Perp_dexs -> Stdlib.Format.pp_print_string fmt "Perp_dexs"
  | All_mids { dex } -> Stdlib.Format.fprintf fmt "All_mids(%S)" dex
  | L2_book { coin } -> Stdlib.Format.fprintf fmt "L2_book(%a)" Coin.pp coin
  | Candles_snapshot { coin; interval; _ } ->
    Stdlib.Format.fprintf
      fmt
      "Candles(%a, %a)"
      Coin.pp
      coin
      Candle_interval.pp
      interval
  | Funding_history { coin; _ } ->
    Stdlib.Format.fprintf fmt "Funding_history(%a)" Coin.pp coin
  | Clearinghouse_state { user; _ } ->
    Stdlib.Format.fprintf fmt "Clearinghouse_state(%a)" Hl_crypto.Address.pp user
  | Spot_clearinghouse_state { user } ->
    Stdlib.Format.fprintf
      fmt
      "Spot_clearinghouse_state(%a)"
      Hl_crypto.Address.pp
      user
  | Open_orders { user; _ } ->
    Stdlib.Format.fprintf fmt "Open_orders(%a)" Hl_crypto.Address.pp user
  | Frontend_open_orders { user; _ } ->
    Stdlib.Format.fprintf fmt "Frontend_open_orders(%a)" Hl_crypto.Address.pp user
  | User_fills { user } ->
    Stdlib.Format.fprintf fmt "User_fills(%a)" Hl_crypto.Address.pp user
  | User_fills_by_time { user; _ } ->
    Stdlib.Format.fprintf fmt "User_fills_by_time(%a)" Hl_crypto.Address.pp user
  | User_funding { user; _ } ->
    Stdlib.Format.fprintf fmt "User_funding(%a)" Hl_crypto.Address.pp user
  | User_fees { user } ->
    Stdlib.Format.fprintf fmt "User_fees(%a)" Hl_crypto.Address.pp user
  | Order_status { user; order_id } ->
    Stdlib.Format.fprintf
      fmt
      "Order_status(%a, %a)"
      Hl_crypto.Address.pp
      user
      Order_id.pp
      order_id
  | Historical_orders { user } ->
    Stdlib.Format.fprintf fmt "Historical_orders(%a)" Hl_crypto.Address.pp user
  | User_non_funding_ledger_updates { user; _ } ->
    Stdlib.Format.fprintf
      fmt
      "User_non_funding_ledger_updates(%a)"
      Hl_crypto.Address.pp
      user
  | Portfolio { user } ->
    Stdlib.Format.fprintf fmt "Portfolio(%a)" Hl_crypto.Address.pp user
  | User_twap_slice_fills { user } ->
    Stdlib.Format.fprintf fmt "User_twap_slice_fills(%a)" Hl_crypto.Address.pp user
  | User_vault_equities { user } ->
    Stdlib.Format.fprintf fmt "User_vault_equities(%a)" Hl_crypto.Address.pp user
  | User_role { user } ->
    Stdlib.Format.fprintf fmt "User_role(%a)" Hl_crypto.Address.pp user
  | User_rate_limit { user } ->
    Stdlib.Format.fprintf fmt "User_rate_limit(%a)" Hl_crypto.Address.pp user
  | Delegator_summary { user } ->
    Stdlib.Format.fprintf fmt "Delegator_summary(%a)" Hl_crypto.Address.pp user
  | Delegations { user } ->
    Stdlib.Format.fprintf fmt "Delegations(%a)" Hl_crypto.Address.pp user
  | Delegator_rewards { user } ->
    Stdlib.Format.fprintf fmt "Delegator_rewards(%a)" Hl_crypto.Address.pp user
  | Delegator_history { user } ->
    Stdlib.Format.fprintf fmt "Delegator_history(%a)" Hl_crypto.Address.pp user
  | Referral { user } ->
    Stdlib.Format.fprintf fmt "Referral(%a)" Hl_crypto.Address.pp user
  | Sub_accounts { user } ->
    Stdlib.Format.fprintf fmt "Sub_accounts(%a)" Hl_crypto.Address.pp user
  | Extra_agents { user } ->
    Stdlib.Format.fprintf fmt "Extra_agents(%a)" Hl_crypto.Address.pp user
  | User_dex_abstraction_state { user } ->
    Stdlib.Format.fprintf
      fmt
      "User_dex_abstraction_state(%a)"
      Hl_crypto.Address.pp
      user
  | User_abstraction_state { user } ->
    Stdlib.Format.fprintf fmt "User_abstraction_state(%a)" Hl_crypto.Address.pp user
;;
