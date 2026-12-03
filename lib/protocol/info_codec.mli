(** Hyperliquid [/info] REST request encoder and domain response decoder.

    {b Representation Invariant (RI):} Produces exact JSON request objects
    matching [hyperliquid/info.py] and parses JSON responses at the trust
    boundary into validated [Hl_domain] types.

    {b Abstraction Function (AF):} Bidirectional translation between
    [Hl_domain.Info_query.t] / domain snapshots and [/info] JSON wire payloads. *)

type decode_error =
  | Json_parse_error of { message : string }
  | Unexpected_json_shape of { field : string; detail : string }
  | Domain_coin_error of Hl_domain.Coin.error
  | Domain_price_error of Hl_domain.Price.error
  | Domain_size_error of Hl_domain.Size.error
  | Domain_decimal_error of Hl_domain.Decimal.error
  | Domain_usd_error of Hl_domain.Usd_amount.error
  | Domain_asset_error of Hl_domain.Asset_spec.error
  | Domain_index_error of Hl_domain.Asset_index.error
  | Domain_leverage_error of Hl_domain.Leverage.error
  | Domain_timestamp_error of Hl_domain.Timestamp_ms.error
  | Domain_cloid_error of Hl_domain.Cloid.error

val encode_query : Hl_domain.Info_query.t -> Yojson.Safe.t

val decode_perp_meta :
  ?dex_offset:int -> Yojson.Safe.t -> (Hl_domain.Asset_spec.t list, decode_error) result

val decode_spot_meta_into_universe :
  Hl_domain.Universe.t -> Yojson.Safe.t -> (Hl_domain.Universe.t, decode_error) result

val decode_all_mids :
  Yojson.Safe.t -> ((Hl_domain.Coin.t * Hl_domain.Price.t) list, decode_error) result

val decode_l2_book :
  Yojson.Safe.t -> (Hl_domain.Market_data.l2_book, decode_error) result

val decode_candles :
  coin:Hl_domain.Coin.t ->
  interval:Hl_domain.Candle_interval.t ->
  Yojson.Safe.t ->
  (Hl_domain.Market_data.candle list, decode_error) result

val decode_open_orders :
  Yojson.Safe.t -> (Hl_domain.Market_data.open_order list, decode_error) result

val decode_user_fills :
  Yojson.Safe.t -> (Hl_domain.Market_data.fill list, decode_error) result

val decode_clearinghouse_state :
  Yojson.Safe.t -> (Hl_domain.Market_data.clearinghouse_state, decode_error) result

val decode_rate_limit :
  Yojson.Safe.t -> (Hl_domain.Market_data.rate_limit, decode_error) result

val parse_json : string -> (Yojson.Safe.t, decode_error) result
val pp_decode_error : Stdlib.Format.formatter -> decode_error -> unit
