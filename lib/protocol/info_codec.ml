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

let pp_decode_error fmt = function
  | Json_parse_error { message } ->
    Stdlib.Format.fprintf fmt "JSON parse error: %s" message
  | Unexpected_json_shape { field; detail } ->
    Stdlib.Format.fprintf fmt "Unexpected JSON shape for %S: %s" field detail
  | Domain_coin_error e -> Hl_domain.Coin.pp_error fmt e
  | Domain_price_error e -> Hl_domain.Price.pp_error fmt e
  | Domain_size_error e -> Hl_domain.Size.pp_error fmt e
  | Domain_decimal_error e -> Hl_domain.Decimal.pp_error fmt e
  | Domain_usd_error e -> Hl_domain.Usd_amount.pp_error fmt e
  | Domain_asset_error e -> Hl_domain.Asset_spec.pp_error fmt e
  | Domain_index_error e -> Hl_domain.Asset_index.pp_error fmt e
  | Domain_leverage_error e -> Hl_domain.Leverage.pp_error fmt e
  | Domain_timestamp_error e -> Hl_domain.Timestamp_ms.pp_error fmt e
  | Domain_cloid_error e -> Hl_domain.Cloid.pp_error fmt e
;;

let json_of_int64 n =
  match Core.Int64.to_int n with
  | Some i -> `Int i
  | None -> `Intlit (Core.Int64.to_string n)
;;

let json_of_ts ts = json_of_int64 (Hl_domain.Timestamp_ms.to_int64 ts)

let json_of_ts_opt = function
  | None -> `Null
  | Some ts -> json_of_ts ts
;;

let encode_time_range ~tag ~extra_fields ~start_time ~end_time =
  let base =
    [ ("type", `String tag) ]
    @ extra_fields
    @ [ ("startTime", json_of_ts start_time) ]
  in
  let fields =
    match end_time with
    | None -> base
    | Some et -> base @ [ ("endTime", json_of_ts et) ]
  in
  `Assoc fields
;;

let encode_query = function
  | Hl_domain.Info_query.Meta { dex } ->
    `Assoc [ ("type", `String "meta"); ("dex", `String dex) ]
  | Hl_domain.Info_query.Meta_and_asset_ctxs ->
    `Assoc [ ("type", `String "metaAndAssetCtxs") ]
  | Hl_domain.Info_query.Spot_meta -> `Assoc [ ("type", `String "spotMeta") ]
  | Hl_domain.Info_query.Spot_meta_and_asset_ctxs ->
    `Assoc [ ("type", `String "spotMetaAndAssetCtxs") ]
  | Hl_domain.Info_query.Perp_dexs -> `Assoc [ ("type", `String "perpDexs") ]
  | Hl_domain.Info_query.All_mids { dex } ->
    `Assoc [ ("type", `String "allMids"); ("dex", `String dex) ]
  | Hl_domain.Info_query.L2_book { coin } ->
    `Assoc [ ("type", `String "l2Book"); ("coin", `String (Hl_domain.Coin.to_string coin)) ]
  | Hl_domain.Info_query.Candles_snapshot { coin; interval; start_time; end_time } ->
    `Assoc
      [ ("type", `String "candleSnapshot")
      ; ( "req"
        , `Assoc
            [ ("coin", `String (Hl_domain.Coin.to_string coin))
            ; ("interval", `String (Hl_domain.Candle_interval.to_string interval))
            ; ("startTime", json_of_ts start_time)
            ; ("endTime", json_of_ts end_time)
            ] )
      ]
  | Hl_domain.Info_query.Funding_history { coin; start_time; end_time } ->
    encode_time_range
      ~tag:"fundingHistory"
      ~extra_fields:[ ("coin", `String (Hl_domain.Coin.to_string coin)) ]
      ~start_time
      ~end_time
  | Hl_domain.Info_query.Clearinghouse_state { user; dex } ->
    `Assoc
      [ ("type", `String "clearinghouseState")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("dex", `String dex)
      ]
  | Hl_domain.Info_query.Spot_clearinghouse_state { user } ->
    `Assoc
      [ ("type", `String "spotClearinghouseState")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Open_orders { user; dex } ->
    `Assoc
      [ ("type", `String "openOrders")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("dex", `String dex)
      ]
  | Hl_domain.Info_query.Frontend_open_orders { user; dex } ->
    `Assoc
      [ ("type", `String "frontendOpenOrders")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("dex", `String dex)
      ]
  | Hl_domain.Info_query.User_fills { user } ->
    `Assoc
      [ ("type", `String "userFills")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_fills_by_time { user; start_time; end_time; aggregation } ->
    let agg =
      match aggregation with
      | Hl_domain.Info_query.Raw_fills -> false
      | Hl_domain.Info_query.Aggregate_by_time -> true
    in
    `Assoc
      [ ("type", `String "userFillsByTime")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("startTime", json_of_ts start_time)
      ; ("endTime", json_of_ts_opt end_time)
      ; ("aggregateByTime", `Bool agg)
      ]
  | Hl_domain.Info_query.User_funding { user; start_time; end_time } ->
    encode_time_range
      ~tag:"userFunding"
      ~extra_fields:[ ("user", `String (Hl_crypto.Address.to_lower_hex user)) ]
      ~start_time
      ~end_time
  | Hl_domain.Info_query.User_fees { user } ->
    `Assoc
      [ ("type", `String "userFees")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Order_status { user; order_id } ->
    let oid_json =
      match order_id with
      | Hl_domain.Order_id.Exchange_oid n -> json_of_int64 n
      | Hl_domain.Order_id.Client_oid c -> `String (Hl_domain.Cloid.to_string c)
    in
    `Assoc
      [ ("type", `String "orderStatus")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("oid", oid_json)
      ]
  | Hl_domain.Info_query.Historical_orders { user } ->
    `Assoc
      [ ("type", `String "historicalOrders")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_non_funding_ledger_updates
      { user; start_time; end_time } ->
    `Assoc
      [ ("type", `String "userNonFundingLedgerUpdates")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("startTime", json_of_ts start_time)
      ; ("endTime", json_of_ts_opt end_time)
      ]
  | Hl_domain.Info_query.Portfolio { user } ->
    `Assoc
      [ ("type", `String "portfolio")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_twap_slice_fills { user } ->
    `Assoc
      [ ("type", `String "userTwapSliceFills")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_vault_equities { user } ->
    `Assoc
      [ ("type", `String "userVaultEquities")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_role { user } ->
    `Assoc
      [ ("type", `String "userRole")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_rate_limit { user } ->
    `Assoc
      [ ("type", `String "userRateLimit")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Delegator_summary { user } ->
    `Assoc
      [ ("type", `String "delegatorSummary")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Delegations { user } ->
    `Assoc
      [ ("type", `String "delegations")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Delegator_rewards { user } ->
    `Assoc
      [ ("type", `String "delegatorRewards")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Delegator_history { user } ->
    `Assoc
      [ ("type", `String "delegatorHistory")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Referral { user } ->
    `Assoc
      [ ("type", `String "referral")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Sub_accounts { user } ->
    `Assoc
      [ ("type", `String "subAccounts")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.Extra_agents { user } ->
    `Assoc
      [ ("type", `String "extraAgents")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_dex_abstraction_state { user } ->
    `Assoc
      [ ("type", `String "userDexAbstraction")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Info_query.User_abstraction_state { user } ->
    `Assoc
      [ ("type", `String "userAbstraction")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
;;

let parse_json s =
  try Ok (Yojson.Safe.from_string s) with
  | Yojson.Json_error msg -> Error (Json_parse_error { message = msg })
;;

let assoc_find field = function
  | `Assoc kvs -> Core.List.Assoc.find kvs ~equal:Core.String.equal field
  | _ -> None
;;

let req_field field json =
  match assoc_find field json with
  | Some v -> Ok v
  | None -> Error (Unexpected_json_shape { field; detail = "missing required field" })
;;

let req_string field json =
  let open Core.Result.Let_syntax in
  let%bind v = req_field field json in
  match v with
  | `String s -> Ok s
  | _ -> Error (Unexpected_json_shape { field; detail = "expected string" })
;;

let req_int field json =
  let open Core.Result.Let_syntax in
  let%bind v = req_field field json in
  match v with
  | `Int i -> Ok i
  | _ -> Error (Unexpected_json_shape { field; detail = "expected int" })
;;

let req_int64 field json =
  let open Core.Result.Let_syntax in
  let%bind v = req_field field json in
  match v with
  | `Int i -> Ok (Int64.of_int i)
  | `Intlit s ->
    (match Core.Int64.of_string_opt s with
     | Some n -> Ok n
     | None -> Error (Unexpected_json_shape { field; detail = "invalid int64" }))
  | _ -> Error (Unexpected_json_shape { field; detail = "expected int64" })
;;

let req_bool field json =
  let open Core.Result.Let_syntax in
  let%bind v = req_field field json in
  match v with
  | `Bool b -> Ok b
  | _ -> Error (Unexpected_json_shape { field; detail = "expected bool" })
;;

let req_list field json =
  let open Core.Result.Let_syntax in
  let%bind v = req_field field json in
  match v with
  | `List xs -> Ok xs
  | _ -> Error (Unexpected_json_shape { field; detail = "expected array" })
;;

let parse_coin raw =
  Hl_domain.Coin.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_coin_error e)
;;

let parse_price raw =
  Hl_domain.Price.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_price_error e)
;;

let parse_size raw =
  Hl_domain.Size.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_size_error e)
;;

let parse_decimal raw =
  Hl_domain.Decimal.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_decimal_error e)
;;

let parse_usd raw =
  Hl_domain.Usd_amount.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_usd_error e)
;;

let parse_non_neg_usd raw =
  Hl_domain.Usd_amount.Non_negative.of_string raw
  |> Core.Result.map_error ~f:(fun e -> Domain_usd_error e)
;;

let parse_ts raw =
  Hl_domain.Timestamp_ms.of_int64 raw
  |> Core.Result.map_error ~f:(fun e -> Domain_timestamp_error e)
;;

let parse_side field = function
  | "B" -> Ok Hl_domain.Side.Buy
  | "A" -> Ok Hl_domain.Side.Sell
  | s ->
    Error
      (Unexpected_json_shape
         { field; detail = "expected \"A\" or \"B\", got " ^ s })
;;

let decode_perp_meta ?(dex_offset = 0) json =
  let open Core.Result.Let_syntax in
  let%bind universe = req_list "universe" json in
  Core.List.mapi universe ~f:(fun idx item ->
    let%bind name = req_string "name" item in
    let%bind coin = parse_coin name in
    let%bind sz_decimals = req_int "szDecimals" item in
    let%bind index =
      Hl_domain.Asset_index.of_int (dex_offset + idx)
      |> Core.Result.map_error ~f:(fun e -> Domain_index_error e)
    in
    let%bind max_leverage =
      match assoc_find "maxLeverage" item with
      | Some (`Int m) ->
        let%map lev =
          Hl_domain.Leverage.of_int ~max_leverage:200 m
          |> Core.Result.map_error ~f:(fun e -> Domain_leverage_error e)
        in
        Some lev
      | _ -> Ok None
    in
    let margin_policy =
      match assoc_find "onlyIsolated" item with
      | Some (`Bool true) -> Hl_domain.Asset_spec.Isolated_only
      | _ -> Hl_domain.Asset_spec.Cross_and_isolated
    in
    Hl_domain.Asset_spec.create
      ~coin
      ~index
      ~sz_decimals
      ~max_leverage
      ~margin_policy
    |> Core.Result.map_error ~f:(fun e -> Domain_asset_error e))
  |> Core.Result.all
;;

let decode_spot_meta_into_universe init_universe json =
  let open Core.Result.Let_syntax in
  let%bind tokens = req_list "tokens" json in
  let%bind universe = req_list "universe" json in
  let%bind token_map =
    Core.List.fold tokens ~init:(Ok Core.Int.Map.empty) ~f:(fun acc_res tok ->
      let%bind acc = acc_res in
      let%bind idx = req_int "index" tok in
      let%bind name = req_string "name" tok in
      let%map sz_dec = req_int "szDecimals" tok in
      Core.Map.set acc ~key:idx ~data:(name, sz_dec))
  in
  Core.List.fold universe ~init:(Ok init_universe) ~f:(fun univ_res spot ->
    let%bind univ = univ_res in
    let%bind name = req_string "name" spot in
    let%bind spot_idx = req_int "index" spot in
    let%bind tok_pair = req_list "tokens" spot in
    match tok_pair with
    | [ `Int base_idx; `Int quote_idx ] ->
      (match (Core.Map.find token_map base_idx, Core.Map.find token_map quote_idx) with
       | Some (base_name, sz_decimals), Some (quote_name, _) ->
         let%bind coin = parse_coin name in
         let%bind index =
           Hl_domain.Asset_index.of_int (10_000 + spot_idx)
           |> Core.Result.map_error ~f:(fun e -> Domain_index_error e)
         in
         let%bind spec =
           Hl_domain.Asset_spec.create
             ~coin
             ~index
             ~sz_decimals
             ~max_leverage:None
             ~margin_policy:Hl_domain.Asset_spec.Cross_and_isolated
           |> Core.Result.map_error ~f:(fun e -> Domain_asset_error e)
         in
         let next_univ = Hl_domain.Universe.add spec univ in
         let alias = base_name ^ "/" ^ quote_name in
         (match Hl_domain.Universe.resolve_name next_univ alias with
          | Ok _ -> Ok next_univ
          | Error _ ->
            (match Hl_domain.Universe.add_alias ~alias ~target:coin next_univ with
             | Ok u -> Ok u
             | Error _ -> Ok next_univ))
       | _ ->
         Error
           (Unexpected_json_shape
              { field = "tokens"; detail = "missing token metadata" }))
    | _ ->
      Error
        (Unexpected_json_shape
           { field = "tokens"; detail = "expected 2 token indices" }))
;;

let decode_all_mids = function
  | `Assoc pairs ->
    let open Core.Result.Let_syntax in
    Core.List.map pairs ~f:(fun (k, v) ->
      match v with
      | `String px_s ->
        let%bind coin = parse_coin k in
        let%map px = parse_price px_s in
        (coin, px)
      | _ ->
        Error
          (Unexpected_json_shape
             { field = k; detail = "expected price string in allMids" }))
    |> Core.Result.all
  | _ -> Error (Unexpected_json_shape { field = "allMids"; detail = "expected object" })
;;

let decode_l2_level item =
  let open Core.Result.Let_syntax in
  let%bind px_s = req_string "px" item in
  let%bind sz_s = req_string "sz" item in
  let%bind n = req_int "n" item in
  let%bind price = parse_price px_s in
  let%map size = parse_size sz_s in
  { Hl_domain.Market_data.price; size; order_count = n }
;;

let decode_l2_book json =
  let open Core.Result.Let_syntax in
  let%bind coin_s = req_string "coin" json in
  let%bind coin = parse_coin coin_s in
  let%bind time_i64 = req_int64 "time" json in
  let%bind time = parse_ts time_i64 in
  let%bind levels = req_list "levels" json in
  match levels with
  | [ `List raw_bids; `List raw_asks ] ->
    let%bind bids = Core.List.map raw_bids ~f:decode_l2_level |> Core.Result.all in
    let%map asks = Core.List.map raw_asks ~f:decode_l2_level |> Core.Result.all in
    { Hl_domain.Market_data.coin; time; bids; asks }
  | _ ->
    Error
      (Unexpected_json_shape
         { field = "levels"; detail = "expected [bids, asks]" })
;;

let decode_candles ~coin ~interval = function
  | `List items ->
    let open Core.Result.Let_syntax in
    Core.List.map items ~f:(fun item ->
      let%bind t_ms = req_int64 "t" item in
      let%bind cap_t_ms = req_int64 "T" item in
      let%bind open_s = req_string "o" item in
      let%bind high_s = req_string "h" item in
      let%bind low_s = req_string "l" item in
      let%bind close_s = req_string "c" item in
      let%bind vol_s = req_string "v" item in
      let%bind trades = req_int "n" item in
      let%bind open_time = parse_ts t_ms in
      let%bind close_time = parse_ts cap_t_ms in
      let%bind open_px = parse_price open_s in
      let%bind high_px = parse_price high_s in
      let%bind low_px = parse_price low_s in
      let%bind close_px = parse_price close_s in
      let%map volume = parse_decimal vol_s in
      { Hl_domain.Market_data.coin
      ; interval
      ; open_time
      ; close_time
      ; open_px
      ; high_px
      ; low_px
      ; close_px
      ; volume
      ; trades
      })
    |> Core.Result.all
  | _ ->
    Error
      (Unexpected_json_shape
         { field = "candleSnapshot"; detail = "expected array" })
;;

let decode_open_orders = function
  | `List items ->
    let open Core.Result.Let_syntax in
    Core.List.map items ~f:(fun item ->
      let%bind coin_s = req_string "coin" item in
      let%bind coin = parse_coin coin_s in
      let%bind oid = req_int64 "oid" item in
      let%bind side_s = req_string "side" item in
      let%bind side = parse_side "side" side_s in
      let%bind px_s = req_string "limitPx" item in
      let%bind limit_price = parse_price px_s in
      let%bind sz_s = req_string "sz" item in
      let%bind size = parse_size sz_s in
      let%bind ts_i64 = req_int64 "timestamp" item in
      let%bind timestamp = parse_ts ts_i64 in
      let%map cloid =
        match assoc_find "cloid" item with
        | Some (`String c_s) ->
          let%map c =
            Hl_domain.Cloid.of_string c_s
            |> Core.Result.map_error ~f:(fun e -> Domain_cloid_error e)
          in
          Some c
        | Some `Null | None -> Ok None
        | Some _ ->
          Error
            (Unexpected_json_shape
               { field = "cloid"; detail = "expected string or null" })
      in
      { Hl_domain.Market_data.coin
      ; oid
      ; side
      ; limit_price
      ; size
      ; timestamp
      ; cloid
      })
    |> Core.Result.all
  | _ ->
    Error
      (Unexpected_json_shape { field = "openOrders"; detail = "expected array" })
;;

let decode_fill item =
  let open Core.Result.Let_syntax in
  let%bind coin_s = req_string "coin" item in
  let%bind coin = parse_coin coin_s in
  let%bind px_s = req_string "px" item in
  let%bind price = parse_price px_s in
  let%bind sz_s = req_string "sz" item in
  let%bind size = parse_size sz_s in
  let%bind side_s = req_string "side" item in
  let%bind side = parse_side "side" side_s in
  let%bind t_i64 = req_int64 "time" item in
  let%bind time = parse_ts t_i64 in
  let%bind start_s = req_string "startPosition" item in
  let%bind start_dec = parse_decimal start_s in
  let start_position = Hl_domain.Signed_size.of_decimal start_dec in
  let%bind dir = req_string "dir" item in
  let%bind pnl_s = req_string "closedPnl" item in
  let%bind closed_pnl = parse_usd pnl_s in
  let%bind oid = req_int64 "oid" item in
  let%bind crossed = req_bool "crossed" item in
  let%bind fee =
    match assoc_find "fee" item with
    | Some (`String f_s) -> parse_usd f_s
    | _ -> Ok Hl_domain.Usd_amount.zero
  in
  let fee_token =
    match assoc_find "feeToken" item with
    | Some (`String ft) -> ft
    | _ -> "USDC"
  in
  Ok
    { Hl_domain.Market_data.coin
    ; price
    ; size
    ; side
    ; time
    ; start_position
    ; dir
    ; closed_pnl
    ; oid
    ; fee
    ; fee_token
    ; crossed
    }
;;

let decode_user_fills = function
  | `List items -> Core.List.map items ~f:decode_fill |> Core.Result.all
  | _ ->
    Error
      (Unexpected_json_shape { field = "userFills"; detail = "expected array" })
;;

let decode_margin_summary json =
  let open Core.Result.Let_syntax in
  let%bind av_s = req_string "accountValue" json in
  let%bind mu_s = req_string "totalMarginUsed" json in
  let%bind ntl_s = req_string "totalNtlPos" json in
  let%bind raw_s = req_string "totalRawUsd" json in
  let%bind account_value = parse_usd av_s in
  let%bind total_margin_used = parse_non_neg_usd mu_s in
  let%bind total_notional_pos = parse_non_neg_usd ntl_s in
  let%map total_raw_usd = parse_usd raw_s in
  { Hl_domain.Market_data.account_value
  ; total_margin_used
  ; total_notional_pos
  ; total_raw_usd
  }
;;

let decode_asset_position item =
  let open Core.Result.Let_syntax in
  let%bind pos = req_field "position" item in
  let%bind coin_s = req_string "coin" pos in
  let%bind coin = parse_coin coin_s in
  let%bind szi_s = req_string "szi" pos in
  let%bind szi_dec = parse_decimal szi_s in
  match Hl_domain.Signed_size.of_decimal szi_dec with
  | Hl_domain.Signed_size.Flat -> Ok (Hl_domain.Position.flat coin)
  | Hl_domain.Signed_size.Long size | Hl_domain.Signed_size.Short size ->
    let side =
      match Hl_domain.Signed_size.of_decimal szi_dec with
      | Hl_domain.Signed_size.Short _ -> Hl_domain.Side.Sell
      | Hl_domain.Signed_size.Long _ | Hl_domain.Signed_size.Flat ->
        Hl_domain.Side.Buy
    in
    let%bind entry_s = req_string "entryPx" pos in
    let%bind entry_price = parse_price entry_s in
    let%bind lev_obj = req_field "leverage" pos in
    let%bind lev_type = req_string "type" lev_obj in
    let%bind lev_val = req_int "value" lev_obj in
    let%bind lev =
      Hl_domain.Leverage.of_int lev_val
      |> Core.Result.map_error ~f:(fun e -> Domain_leverage_error e)
    in
    let%bind leverage =
      match lev_type with
      | "cross" -> Ok (Hl_domain.Leverage.Cross lev)
      | "isolated" ->
        let%bind raw_usd_s = req_string "rawUsd" lev_obj in
        let%map raw_usd = parse_usd raw_usd_s in
        Hl_domain.Leverage.Isolated { leverage = lev; raw_usd }
      | other ->
        Error
          (Unexpected_json_shape
             { field = "leverage.type"; detail = "unknown type " ^ other })
    in
    let%bind mu_s = req_string "marginUsed" pos in
    let%bind margin_used = parse_non_neg_usd mu_s in
    let%map liquidation_price =
      match assoc_find "liquidationPx" pos with
      | Some (`String lpx_s) ->
        let%map px = parse_price lpx_s in
        Some px
      | Some `Null | None -> Ok None
      | Some _ ->
        Error
          (Unexpected_json_shape
             { field = "liquidationPx"; detail = "expected string or null" })
    in
    Hl_domain.Position.Open
      { coin
      ; side
      ; size
      ; entry_price
      ; leverage
      ; margin_used
      ; liquidation_price
      }
;;

let decode_clearinghouse_state json =
  let open Core.Result.Let_syntax in
  let%bind ms_json = req_field "marginSummary" json in
  let%bind cms_json = req_field "crossMarginSummary" json in
  let%bind margin_summary = decode_margin_summary ms_json in
  let%bind cross_margin_summary = decode_margin_summary cms_json in
  let%bind wd_s = req_string "withdrawable" json in
  let%bind withdrawable = parse_non_neg_usd wd_s in
  let%bind asset_positions = req_list "assetPositions" json in
  let%map positions =
    Core.List.map asset_positions ~f:decode_asset_position |> Core.Result.all
  in
  { Hl_domain.Market_data.margin_summary
  ; cross_margin_summary
  ; withdrawable
  ; positions
  }
;;

let decode_rate_limit json =
  let open Core.Result.Let_syntax in
  let%bind vlm_s = req_string "cumVlm" json in
  let%bind cum_volume = parse_decimal vlm_s in
  let%bind n_requests_used = req_int64 "nRequestsUsed" json in
  let%map n_requests_cap = req_int64 "nRequestsCap" json in
  { Hl_domain.Market_data.cum_volume; n_requests_used; n_requests_cap }
;;
