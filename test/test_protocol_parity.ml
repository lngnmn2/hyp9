let unwrap_ok ~msg = function
  | Ok x -> x
  | Error e -> Alcotest.failf "%s: %s" msg e
;;

let load_vectors () =
  let path = "golden/vectors.json" in
  let raw = Stdio.In_channel.read_all path in
  Yojson.Safe.from_string raw
;;

let coin_exn s =
  Hl_domain.Coin.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Coin.pp_error e)
  |> unwrap_ok ~msg:("coin " ^ s)
;;

let price_exn s =
  Hl_domain.Price.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Price.pp_error e)
  |> unwrap_ok ~msg:("price " ^ s)
;;

let size_exn s =
  Hl_domain.Size.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Size.pp_error e)
  |> unwrap_ok ~msg:("size " ^ s)
;;

let usd_exn s =
  Hl_domain.Usd_amount.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Usd_amount.pp_error e)
  |> unwrap_ok ~msg:("usd " ^ s)
;;

let dec_exn s =
  Hl_domain.Decimal.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Decimal.pp_error e)
  |> unwrap_ok ~msg:("dec " ^ s)
;;

let addr_exn s =
  Hl_crypto.Address.of_hex s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_crypto.Address.pp_error e)
  |> unwrap_ok ~msg:("addr " ^ s)
;;

let utf8_exn s =
  Hl_crypto.Utf8_text.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_crypto.Utf8_text.pp_error e)
  |> unwrap_ok ~msg:("utf8 " ^ s)
;;

let cloid_exn s =
  Hl_domain.Cloid.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Cloid.pp_error e)
  |> unwrap_ok ~msg:("cloid " ^ s)
;;

let cloid_int_exn n =
  Hl_domain.Cloid.of_int64 n
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Cloid.pp_error e)
  |> unwrap_ok ~msg:"cloid_int"
;;

let ts_exn n =
  Hl_domain.Timestamp_ms.of_int64 n
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Timestamp_ms.pp_error e)
  |> unwrap_ok ~msg:"ts"
;;

let lev_exn n =
  Hl_domain.Leverage.of_int n
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Leverage.pp_error e)
  |> unwrap_ok ~msg:"lev"
;;

let hex_of_raw raw =
  Core.String.init (Core.String.length raw * 2) ~f:(fun idx ->
    let byte = Core.Char.to_int raw.[idx / 2] in
    let nib =
      match Core.Int.equal (idx mod 2) 0 with
      | true -> (byte lsr 4) land 0xF
      | false -> byte land 0xF
    in
    match nib < 10 with
    | true -> Core.Char.of_int_exn (Core.Char.to_int '0' + nib)
    | false -> Core.Char.of_int_exn (Core.Char.to_int 'a' + (nib - 10)))
;;

let build_universe root =
  let meta_json = Yojson.Safe.Util.member "meta" root in
  let spot_json = Yojson.Safe.Util.member "spot_meta" root in
  let perp_specs =
    Hl_protocol.Info_codec.decode_perp_meta meta_json
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_protocol.Info_codec.pp_decode_error e)
    |> unwrap_ok ~msg:"decode_perp_meta"
  in
  let u0 = Hl_domain.Universe.of_specs perp_specs in
  Hl_protocol.Info_codec.decode_spot_meta_into_universe u0 spot_json
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_protocol.Info_codec.pp_decode_error e)
  |> unwrap_ok ~msg:"decode_spot_meta"
;;

let action_of_vector_name ~other_addr ~vault_addr ~sub_addr ~agent_addr ~nonce =
  let cloid1 = cloid_int_exn 1L in
  let cloid2 = cloid_exn "0x1234567890abcdef1234567890abcdef" in
  let builder =
    Hl_domain.Builder_fee.create ~builder:other_addr ~tenths_of_bps:10
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_domain.Builder_fee.pp_error e)
    |> unwrap_ok ~msg:"builder"
  in
  function
  | "order_limit_gtc" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Buy
              ~size:(size_exn "0.001")
              ~limit_price:(price_exn "50000")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Gtc)
              ~reduce_only:Hl_domain.Reduce_only.Allow_increase
              ~cloid:(Some cloid1)
          ]
      ; builder = None
      ; grouping = Hl_domain.Grouping.Na
      }
  | "order_limit_alo_testnet" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "ETH")
              ~side:Hl_domain.Side.Sell
              ~size:(size_exn "1.25")
              ~limit_price:(price_exn "3200.5")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Alo)
              ~reduce_only:Hl_domain.Reduce_only.Reduce_only
              ~cloid:None
          ]
      ; builder = None
      ; grouping = Hl_domain.Grouping.Na
      }
  | "order_trigger_tp_market_with_builder" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "SOL")
              ~side:Hl_domain.Side.Sell
              ~size:(size_exn "10")
              ~limit_price:(price_exn "180")
              ~order_kind:
                (Hl_domain.Order_kind.Trigger
                   { trigger_price = price_exn "175.5"
                   ; execution = Hl_domain.Order_kind.Market_trigger
                   ; tpsl = Hl_domain.Order_kind.Take_profit
                   })
              ~reduce_only:Hl_domain.Reduce_only.Reduce_only
              ~cloid:None
          ]
      ; builder = Some builder
      ; grouping = Hl_domain.Grouping.Na
      }
  | "order_trigger_sl_limit_vault_expires" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Sell
              ~size:(size_exn "0.01")
              ~limit_price:(price_exn "45000")
              ~order_kind:
                (Hl_domain.Order_kind.Trigger
                   { trigger_price = price_exn "45500"
                   ; execution = Hl_domain.Order_kind.Limit_trigger
                   ; tpsl = Hl_domain.Order_kind.Stop_loss
                   })
              ~reduce_only:Hl_domain.Reduce_only.Reduce_only
              ~cloid:(Some cloid2)
          ]
      ; builder = None
      ; grouping = Hl_domain.Grouping.Na
      }
  | "bulk_orders_normal_tpsl" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Buy
              ~size:(size_exn "0.01")
              ~limit_price:(price_exn "50000")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Gtc)
              ~reduce_only:Hl_domain.Reduce_only.Allow_increase
              ~cloid:None
          ; Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Sell
              ~size:(size_exn "0.01")
              ~limit_price:(price_exn "55000")
              ~order_kind:
                (Hl_domain.Order_kind.Trigger
                   { trigger_price = price_exn "55000"
                   ; execution = Hl_domain.Order_kind.Market_trigger
                   ; tpsl = Hl_domain.Order_kind.Take_profit
                   })
              ~reduce_only:Hl_domain.Reduce_only.Reduce_only
              ~cloid:None
          ]
      ; builder = None
      ; grouping = Hl_domain.Grouping.Normal_tpsl
      }
  | "modify_order_by_oid" ->
    Hl_domain.Trading_action.Batch_modify
      [ { target_oid = Hl_domain.Order_id.Exchange_oid 123456789L
        ; replacement =
            Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Buy
              ~size:(size_exn "0.002")
              ~limit_price:(price_exn "50100")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Gtc)
              ~reduce_only:Hl_domain.Reduce_only.Allow_increase
              ~cloid:(Some cloid1)
        }
      ]
  | "modify_order_by_cloid" ->
    Hl_domain.Trading_action.Batch_modify
      [ { target_oid = Hl_domain.Order_id.Client_oid cloid2
        ; replacement =
            Hl_domain.Order_intent.create
              ~coin:(coin_exn "ETH")
              ~side:Hl_domain.Side.Sell
              ~size:(size_exn "0.5")
              ~limit_price:(price_exn "3100")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Ioc)
              ~reduce_only:Hl_domain.Reduce_only.Reduce_only
              ~cloid:None
        }
      ]
  | "market_open_with_px" ->
    Hl_domain.Trading_action.Place_orders
      { orders =
          [ Hl_domain.Order_intent.create
              ~coin:(coin_exn "BTC")
              ~side:Hl_domain.Side.Buy
              ~size:(size_exn "0.005")
              ~limit_price:(price_exn "52500")
              ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Ioc)
              ~reduce_only:Hl_domain.Reduce_only.Allow_increase
              ~cloid:None
          ]
      ; builder = None
      ; grouping = Hl_domain.Grouping.Na
      }
  | "cancel" ->
    Hl_domain.Trading_action.Cancel_orders [ { coin = coin_exn "BTC"; oid = 987654321L } ]
  | "cancel_by_cloid" ->
    Hl_domain.Trading_action.Cancel_by_cloid [ { coin = coin_exn "ETH"; cloid = cloid1 } ]
  | "schedule_cancel_set" ->
    Hl_domain.Trading_action.Schedule_cancel { cancel_time = Some (ts_exn 1700000120000L) }
  | "schedule_cancel_clear" ->
    Hl_domain.Trading_action.Schedule_cancel { cancel_time = None }
  | "update_leverage_cross" ->
    Hl_domain.Trading_action.Update_leverage
      { coin = coin_exn "BTC"
      ; margin_mode = Hl_domain.Margin_mode.Cross
      ; leverage = lev_exn 20
      }
  | "update_leverage_isolated" ->
    Hl_domain.Trading_action.Update_leverage
      { coin = coin_exn "SOL"
      ; margin_mode = Hl_domain.Margin_mode.Isolated
      ; leverage = lev_exn 5
      }
  | "update_isolated_margin_add" ->
    Hl_domain.Trading_action.Update_isolated_margin
      { coin = coin_exn "BTC"; delta_usd = usd_exn "25.5" }
  | "update_isolated_margin_remove" ->
    Hl_domain.Trading_action.Update_isolated_margin
      { coin = coin_exn "BTC"; delta_usd = usd_exn "-10.25" }
  | "set_referrer" ->
    Hl_domain.Trading_action.Set_referrer { code = utf8_exn "HYPERCODE" }
  | "create_sub_account" ->
    Hl_domain.Trading_action.Create_sub_account { name = utf8_exn "alpha-sub" }
  | "sub_account_transfer" ->
    Hl_domain.Trading_action.Sub_account_transfer
      { sub_account_user = sub_addr
      ; direction = Hl_domain.Trading_action.Deposit
      ; micro_usd = 1000000L
      }
  | "sub_account_spot_transfer" ->
    Hl_domain.Trading_action.Sub_account_spot_transfer
      { sub_account_user = sub_addr
      ; direction = Hl_domain.Trading_action.Withdraw
      ; token = utf8_exn "USDC"
      ; amount = dec_exn "12.5"
      }
  | "vault_usd_transfer" ->
    Hl_domain.Trading_action.Vault_transfer
      { vault_address = vault_addr
      ; direction = Hl_domain.Trading_action.Deposit
      ; micro_usd = 5000000L
      }
  | "agent_enable_dex_abstraction" ->
    Hl_domain.Trading_action.Agent_enable_dex_abstraction
  | "agent_set_abstraction" ->
    Hl_domain.Trading_action.Agent_set_abstraction
      Hl_domain.Trading_action.Agent_unified_account
  | "noop" -> Hl_domain.Trading_action.Noop
  | "usd_transfer" ->
    Hl_domain.Trading_action.Usd_transfer
      { destination = other_addr; amount = dec_exn "100.5"; time = nonce }
  | "spot_transfer" ->
    Hl_domain.Trading_action.Spot_transfer
      { destination = other_addr
      ; token = utf8_exn "PURR:0x1234"
      ; amount = dec_exn "25.25"
      ; time = nonce
      }
  | "withdraw_from_bridge" ->
    Hl_domain.Trading_action.Withdraw_from_bridge
      { destination = other_addr; amount = dec_exn "50.25"; time = nonce }
  | "usd_class_transfer_to_perp" ->
    Hl_domain.Trading_action.Usd_class_transfer
      { amount = dec_exn "10.5"
      ; direction = Hl_domain.Trading_action.Spot_to_perp
      ; vault_address = None
      ; nonce
      }
  | "usd_class_transfer_with_vault" ->
    Hl_domain.Trading_action.Usd_class_transfer
      { amount = dec_exn "10.5"
      ; direction = Hl_domain.Trading_action.Perp_to_spot
      ; vault_address = Some vault_addr
      ; nonce
      }
  | "send_asset" ->
    Hl_domain.Trading_action.Send_asset
      { destination = other_addr
      ; source_dex = utf8_exn ""
      ; destination_dex = utf8_exn "spot"
      ; token = utf8_exn "USDC"
      ; amount = dec_exn "42.75"
      ; from_sub_account = Some sub_addr
      ; nonce
      }
  | "approve_builder_fee" ->
    Hl_domain.Trading_action.Approve_builder_fee
      { builder = other_addr; max_fee_rate = utf8_exn "0.01%"; nonce }
  | "token_delegate" ->
    Hl_domain.Trading_action.Token_delegate
      { validator = other_addr
      ; wei = 100000000L
      ; direction = Hl_domain.Trading_action.Delegate
      ; nonce
      }
  | "user_dex_abstraction" ->
    Hl_domain.Trading_action.User_dex_abstraction
      { user = other_addr; toggle = Hl_domain.Trading_action.Enable; nonce }
  | "user_set_abstraction" ->
    Hl_domain.Trading_action.User_set_abstraction
      { user = other_addr
      ; abstraction = Hl_domain.Trading_action.User_unified_account
      ; nonce
      }
  | "convert_to_multi_sig_user" ->
    Hl_domain.Trading_action.Convert_to_multi_sig_user
      { authorized_users = [ sub_addr; other_addr ]; threshold = 2; nonce }
  | "approve_agent_named" ->
    Hl_domain.Trading_action.Approve_agent
      { agent_address = agent_addr
      ; agent_name = Some (utf8_exn "bot-1")
      ; nonce
      }
  | "approve_agent_unnamed" ->
    Hl_domain.Trading_action.Approve_agent
      { agent_address = agent_addr; agent_name = None; nonce }
  | other -> Alcotest.failf "Unknown exchange vector name: %s" other
;;

let info_query_of_vector_name ~other_addr =
  let cloid1 = cloid_int_exn 1L in
  let t0 = ts_exn 1700000000000L in
  let t1 = ts_exn 1700003600000L in
  function
  | "meta" -> Hl_domain.Info_query.Meta { dex = "" }
  | "meta_and_asset_ctxs" -> Hl_domain.Info_query.Meta_and_asset_ctxs
  | "spot_meta" -> Hl_domain.Info_query.Spot_meta
  | "spot_meta_and_asset_ctxs" -> Hl_domain.Info_query.Spot_meta_and_asset_ctxs
  | "perp_dexs" -> Hl_domain.Info_query.Perp_dexs
  | "all_mids" -> Hl_domain.Info_query.All_mids { dex = "" }
  | "l2_snapshot" -> Hl_domain.Info_query.L2_book { coin = coin_exn "BTC" }
  | "candles_snapshot" ->
    Hl_domain.Info_query.Candles_snapshot
      { coin = coin_exn "ETH"
      ; interval = Hl_domain.Candle_interval.H1
      ; start_time = t0
      ; end_time = t1
      }
  | "funding_history" ->
    Hl_domain.Info_query.Funding_history
      { coin = coin_exn "BTC"; start_time = t0; end_time = Some t1 }
  | "user_state" ->
    Hl_domain.Info_query.Clearinghouse_state { user = other_addr; dex = "" }
  | "spot_user_state" ->
    Hl_domain.Info_query.Spot_clearinghouse_state { user = other_addr }
  | "open_orders" -> Hl_domain.Info_query.Open_orders { user = other_addr; dex = "" }
  | "frontend_open_orders" ->
    Hl_domain.Info_query.Frontend_open_orders { user = other_addr; dex = "" }
  | "user_fills" -> Hl_domain.Info_query.User_fills { user = other_addr }
  | "user_fills_by_time" ->
    Hl_domain.Info_query.User_fills_by_time
      { user = other_addr
      ; start_time = t0
      ; end_time = Some t1
      ; aggregation = Hl_domain.Info_query.Aggregate_by_time
      }
  | "user_funding_history" ->
    Hl_domain.Info_query.User_funding
      { user = other_addr; start_time = t0; end_time = None }
  | "user_fees" -> Hl_domain.Info_query.User_fees { user = other_addr }
  | "query_order_by_oid" ->
    Hl_domain.Info_query.Order_status
      { user = other_addr; order_id = Hl_domain.Order_id.Exchange_oid 555L }
  | "query_order_by_cloid" ->
    Hl_domain.Info_query.Order_status
      { user = other_addr; order_id = Hl_domain.Order_id.Client_oid cloid1 }
  | "historical_orders" -> Hl_domain.Info_query.Historical_orders { user = other_addr }
  | "user_non_funding_ledger_updates" ->
    Hl_domain.Info_query.User_non_funding_ledger_updates
      { user = other_addr; start_time = t0; end_time = None }
  | "portfolio" -> Hl_domain.Info_query.Portfolio { user = other_addr }
  | "user_twap_slice_fills" ->
    Hl_domain.Info_query.User_twap_slice_fills { user = other_addr }
  | "user_vault_equities" ->
    Hl_domain.Info_query.User_vault_equities { user = other_addr }
  | "user_role" -> Hl_domain.Info_query.User_role { user = other_addr }
  | "user_rate_limit" -> Hl_domain.Info_query.User_rate_limit { user = other_addr }
  | "user_staking_summary" ->
    Hl_domain.Info_query.Delegator_summary { user = other_addr }
  | "user_staking_delegations" -> Hl_domain.Info_query.Delegations { user = other_addr }
  | "user_staking_rewards" ->
    Hl_domain.Info_query.Delegator_rewards { user = other_addr }
  | "delegator_history" -> Hl_domain.Info_query.Delegator_history { user = other_addr }
  | "query_referral_state" -> Hl_domain.Info_query.Referral { user = other_addr }
  | "query_sub_accounts" -> Hl_domain.Info_query.Sub_accounts { user = other_addr }
  | "extra_agents" -> Hl_domain.Info_query.Extra_agents { user = other_addr }
  | "query_user_dex_abstraction_state" ->
    Hl_domain.Info_query.User_dex_abstraction_state { user = other_addr }
  | "query_user_abstraction_state" ->
    Hl_domain.Info_query.User_abstraction_state { user = other_addr }
  | other -> Alcotest.failf "Unknown info vector name: %s" other
;;

let test_exchange_golden_parity () =
  let root = load_vectors () in
  let universe = build_universe root in
  let privkey =
    Yojson.Safe.Util.(root |> member "private_key" |> to_string)
    |> Hl_crypto.Private_key.of_hex
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Private_key.pp_error e)
    |> unwrap_ok ~msg:"privkey"
  in
  let other_addr = addr_exn Yojson.Safe.Util.(root |> member "other_address" |> to_string) in
  let vault_addr = addr_exn Yojson.Safe.Util.(root |> member "vault_address" |> to_string) in
  let sub_addr = addr_exn Yojson.Safe.Util.(root |> member "sub_address" |> to_string) in
  let agent_addr = addr_exn Yojson.Safe.Util.(root |> member "agent_address" |> to_string) in
  let vectors = Yojson.Safe.Util.(root |> member "exchange_vectors" |> to_list) in
  Alcotest.(check bool) "has >= 35 exchange vectors" true (Core.List.length vectors >= 35);
  Core.List.iter vectors ~f:(fun v ->
    let name = Yojson.Safe.Util.(v |> member "name" |> to_string) in
    let is_mainnet = Yojson.Safe.Util.(v |> member "is_mainnet" |> to_bool) in
    let env =
      match is_mainnet with
      | true -> Hl_domain.Chain_environment.Mainnet
      | false -> Hl_domain.Chain_environment.Testnet
    in
    let account_scope =
      match Yojson.Safe.Util.(v |> member "vault_address") with
      | `String s -> Hl_domain.Account_scope.Vault (addr_exn s)
      | `Null -> Hl_domain.Account_scope.Primary_account
      | _ -> Alcotest.failf "%s: invalid vault_address" name
    in
    let expires_after =
      match Yojson.Safe.Util.(v |> member "expires_after") with
      | `Int i -> Some (ts_exn (Int64.of_int i))
      | `Intlit s -> Some (ts_exn (Core.Int64.of_string s))
      | `Null -> None
      | _ -> Alcotest.failf "%s: invalid expires_after" name
    in
    let nonce_i64 =
      match Yojson.Safe.Util.(v |> member "nonce") with
      | `Int i -> Int64.of_int i
      | `Intlit s -> Core.Int64.of_string s
      | _ -> Alcotest.failf "%s: invalid nonce" name
    in
    let nonce = ts_exn nonce_i64 in
    let action =
      action_of_vector_name ~other_addr ~vault_addr ~sub_addr ~agent_addr ~nonce name
    in
    let signed =
      Hl_protocol.Hyperliquid_signer.sign_action
        ~env
        ~key:privkey
        ~universe
        ~account_scope
        ~nonce
        ~expires_after
        action
      |> Core.Result.map_error ~f:(fun e ->
        Stdlib.Format.asprintf "%a" Hl_protocol.Hyperliquid_signer.pp_error e)
      |> unwrap_ok ~msg:("sign " ^ name)
    in
    (match Yojson.Safe.Util.(v |> member "msgpack_hex") with
     | `String expected_mp ->
       let actual_mp =
         hex_of_raw (Hl_protocol.Msgpack_wire.pack_bytes signed.action_wire)
       in
       Alcotest.(check string) (name ^ " msgpack_hex") expected_mp actual_mp
     | `Null -> ()
     | _ -> Alcotest.failf "%s: invalid msgpack_hex" name);
    (match (Yojson.Safe.Util.(v |> member "action_hash"), signed.action_hash_opt) with
     | `String expected_ah, Some actual_ah ->
       Alcotest.(check string)
         (name ^ " action_hash")
         expected_ah
         (Hl_crypto.Bytes32.to_0x_hex actual_ah)
     | `Null, None -> ()
     | _ -> Alcotest.failf "%s: action_hash presence mismatch" name);
    (match Yojson.Safe.Util.(v |> member "signing_digest") with
     | `String expected_digest ->
       Alcotest.(check string)
         (name ^ " signing_digest")
         expected_digest
         (Hl_crypto.Bytes32.to_0x_hex signed.signing_digest)
     | `Null -> ()
     | _ -> Alcotest.failf "%s: invalid signing_digest" name);
    let expected_payload = Yojson.Safe.Util.member "payload" v in
    Alcotest.(check string)
      (name ^ " full JSON payload")
      (Yojson.Safe.to_string expected_payload)
      (Yojson.Safe.to_string signed.json_payload))
;;

let test_info_golden_parity () =
  let root = load_vectors () in
  let other_addr = addr_exn Yojson.Safe.Util.(root |> member "other_address" |> to_string) in
  let vectors = Yojson.Safe.Util.(root |> member "info_vectors" |> to_list) in
  Alcotest.(check bool) "has >= 30 info vectors" true (Core.List.length vectors >= 30);
  Core.List.iter vectors ~f:(fun v ->
    let name = Yojson.Safe.Util.(v |> member "name" |> to_string) in
    let expected_payload = Yojson.Safe.Util.member "payload" v in
    let query = info_query_of_vector_name ~other_addr name in
    let actual_payload = Hl_protocol.Info_codec.encode_query query in
    Alcotest.(check string)
      (name ^ " info payload")
      (Yojson.Safe.to_string expected_payload)
      (Yojson.Safe.to_string actual_payload))
;;

let test_slippage_golden_parity () =
  let root = load_vectors () in
  let universe = build_universe root in
  let checks = Yojson.Safe.Util.(root |> member "slippage_checks" |> to_list) in
  Core.List.iter checks ~f:(fun c ->
    let coin_s = Yojson.Safe.Util.(c |> member "coin" |> to_string) in
    let is_buy = Yojson.Safe.Util.(c |> member "is_buy" |> to_bool) in
    let slip_f = Yojson.Safe.Util.(c |> member "slippage" |> to_float) in
    let px_f = Yojson.Safe.Util.(c |> member "px" |> to_float) in
    let exp_f = Yojson.Safe.Util.(c |> member "expected" |> to_float) in
    let asset =
      Hl_domain.Universe.resolve_name universe coin_s
      |> Core.Result.map_error ~f:(fun e ->
        Stdlib.Format.asprintf "%a" Hl_domain.Universe.pp_error e)
      |> unwrap_ok ~msg:coin_s
    in
    let side = Hl_domain.Side.of_is_buy is_buy in
    let slippage = dec_exn (Stdlib.Printf.sprintf "%.10g" slip_f) in
    let reference_price = price_exn (Stdlib.Printf.sprintf "%.10g" px_f) in
    let expected = price_exn (Stdlib.Printf.sprintf "%.10g" exp_f) in
    let actual =
      Hl_domain.Order_intent.slippage_limit_price
        ~asset
        ~side
        ~slippage
        ~reference_price
      |> Core.Result.map_error ~f:(fun e ->
        Stdlib.Format.asprintf "%a" Hl_domain.Order_intent.pp_error e)
      |> unwrap_ok ~msg:"slippage"
    in
    Alcotest.(check string)
      ("slippage " ^ coin_s)
      (Hl_domain.Price.to_string expected)
      (Hl_domain.Price.to_string actual))
;;

let test_decoders () =
  let l2_json =
    Yojson.Safe.from_string
      {|{"coin":"BTC","time":1700000000000,"levels":[[{"px":"50000","sz":"1.5","n":3}],[{"px":"50010","sz":"2.0","n":1}]]}|}
  in
  let book =
    Hl_protocol.Info_codec.decode_l2_book l2_json
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_protocol.Info_codec.pp_decode_error e)
    |> unwrap_ok ~msg:"l2"
  in
  Alcotest.(check string)
    "spread"
    "10"
    (match Hl_domain.Market_data.spread book with
     | Some d -> Hl_domain.Decimal.to_string d
     | None -> "");
  let ch_json =
    Yojson.Safe.from_string
      {|{
        "assetPositions": [{
          "position": {
            "coin": "BTC",
            "entryPx": "50000",
            "leverage": {"type": "cross", "value": 20},
            "liquidationPx": "47500",
            "marginUsed": "2500",
            "positionValue": "50000",
            "returnOnEquity": "0.1",
            "szi": "1.0",
            "unrealizedPnl": "250"
          },
          "type": "oneWay"
        }],
        "crossMarginSummary": {"accountValue": "10000", "totalMarginUsed": "2500", "totalNtlPos": "50000", "totalRawUsd": "10000"},
        "marginSummary": {"accountValue": "10000", "totalMarginUsed": "2500", "totalNtlPos": "50000", "totalRawUsd": "10000"},
        "withdrawable": "7500"
      }|}
  in
  let state =
    Hl_protocol.Info_codec.decode_clearinghouse_state ch_json
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_protocol.Info_codec.pp_decode_error e)
    |> unwrap_ok ~msg:"ch"
  in
  Alcotest.(check int) "1 position" 1 (Core.List.length state.positions);
  let ws_all_mids =
    {|{"channel":"allMids","data":{"mids":{"BTC":"50123.5","ETH":"3200"}}}|}
  in
  match Hl_protocol.Ws_codec.decode_message ws_all_mids with
  | Ok (Hl_domain.Ws_event.All_mids xs) ->
    Alcotest.(check int) "2 mids" 2 (Core.List.length xs)
  | _ -> Alcotest.fail "expected All_mids ws event"
;;

let () =
  Alcotest.run
    "hl_protocol_parity"
    [ ( "golden_parity"
      , [ Alcotest.test_case "37_exchange_actions" `Quick test_exchange_golden_parity
        ; Alcotest.test_case "35_info_queries" `Quick test_info_golden_parity
        ; Alcotest.test_case "slippage_price" `Quick test_slippage_golden_parity
        ] )
    ; "codecs", [ Alcotest.test_case "response_and_ws_decoders" `Quick test_decoders ]
    ]
;;
