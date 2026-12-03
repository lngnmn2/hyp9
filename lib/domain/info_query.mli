(** Closed Initial Algebra of read-only Hyperliquid Info API queries.

    {b Representation Invariant (RI):} Every query variant carries validated
    domain identifiers ([Hl_crypto.Address.t], [Coin.t], [Timestamp_ms.t],
    [Order_id.t], [Candle_interval.t]).

    {b Abstraction Function (AF):} Pure query AST covering market metadata,
    order books, candles, funding history, clearinghouse positions, open
    orders, fills, rate limits, staking, and subaccount state. *)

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

val pp : Stdlib.Format.formatter -> t -> unit
