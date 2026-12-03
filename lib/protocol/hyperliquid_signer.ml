type signed_request =
  { action_wire : Msgpack_wire.t
  ; action_hash_opt : Hl_crypto.Bytes32.t option
  ; signing_digest : Hl_crypto.Bytes32.t
  ; signature : Hl_crypto.Signature.t
  ; nonce : Hl_domain.Timestamp_ms.t
  ; vault_address : Hl_crypto.Address.t option
  ; expires_after : Hl_domain.Timestamp_ms.t option
  ; json_payload : Yojson.Safe.t
  }

type error =
  | Universe_error of Hl_domain.Universe.error
  | Decimal_error of Hl_domain.Decimal.error
  | Keccak_error of Hl_crypto.Keccak.error
  | Eip712_error of Eip712.error
  | Signature_error of Hl_crypto.Signature.error

let pp_error fmt = function
  | Universe_error e -> Hl_domain.Universe.pp_error fmt e
  | Decimal_error e -> Hl_domain.Decimal.pp_error fmt e
  | Keccak_error e -> Hl_crypto.Keccak.pp_error fmt e
  | Eip712_error e -> Eip712.pp_error fmt e
  | Signature_error e -> Hl_crypto.Signature.pp_error fmt e
;;

let be_bytes8_of_timestamp ts =
  let n = Hl_domain.Timestamp_ms.to_int64 ts in
  Core.String.init 8 ~f:(fun idx ->
    let shift = (7 - idx) * 8 in
    let byte =
      Int64.to_int (Int64.logand (Int64.shift_right_logical n shift) 0xFFL)
    in
    Core.Char.of_int_exn byte)
;;

let action_hash ~action ~vault_address ~nonce ~expires_after =
  let packed = Msgpack_wire.pack_bytes action in
  let nonce_bytes = be_bytes8_of_timestamp nonce in
  let vault_bytes =
    match vault_address with
    | None -> "\x00"
    | Some addr -> "\x01" ^ Hl_crypto.Address.to_raw addr
  in
  let expires_bytes =
    match expires_after with
    | None -> ""
    | Some exp -> "\x00" ^ be_bytes8_of_timestamp exp
  in
  let preimage = packed ^ nonce_bytes ^ vault_bytes ^ expires_bytes in
  Hl_crypto.Keccak.hash_keccak256 preimage
  |> Core.Result.map_error ~f:(fun e -> Keccak_error e)
;;

let l1_domain =
  { Eip712.name = "Exchange"
  ; version = "1"
  ; chain_id = Z.of_int 1337
  ; verifying_contract = Hl_crypto.Address.zero
  }
;;

let user_signed_chain_id_hex = "0x66eee"
let user_signed_chain_id_z = Z.of_int 0x66eee

let user_signed_domain =
  { Eip712.name = "HyperliquidSignTransaction"
  ; version = "1"
  ; chain_id = user_signed_chain_id_z
  ; verifying_contract = Hl_crypto.Address.zero
  }
;;

let phantom_source_tag = function
  | Hl_domain.Chain_environment.Mainnet -> "a"
  | Hl_domain.Chain_environment.Testnet | Hl_domain.Chain_environment.Local -> "b"
;;

let hyperliquid_chain_name = function
  | Hl_domain.Chain_environment.Mainnet -> "Mainnet"
  | Hl_domain.Chain_environment.Testnet | Hl_domain.Chain_environment.Local ->
    "Testnet"
;;

let l1_signing_digest ~env ~action_hash =
  let fields =
    [ { Eip712.name = "source"
      ; field_type = Eip712.T_string
      ; value = Eip712.V_string (phantom_source_tag env)
      }
    ; { Eip712.name = "connectionId"
      ; field_type = Eip712.T_bytes32
      ; value = Eip712.V_bytes32 action_hash
      }
    ]
  in
  Eip712.signing_digest ~domain:l1_domain ~primary_type:"Agent" ~fields
  |> Core.Result.map_error ~f:(fun e -> Eip712_error e)
;;

let wire_decimal d =
  Hl_domain.Decimal.to_wire_string d
  |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
;;

let order_type_to_wire = function
  | Hl_domain.Order_kind.Limit tif ->
    Ok
      (Msgpack_wire.Map
         [ ( "limit"
           , Msgpack_wire.Map
               [ ("tif", Msgpack_wire.String (Hl_domain.Time_in_force.to_string tif))
               ] )
         ])
  | Hl_domain.Order_kind.Trigger { trigger_price; execution; tpsl } ->
    let open Core.Result.Let_syntax in
    let%map trig_px = wire_decimal (Hl_domain.Price.to_decimal trigger_price) in
    let is_market =
      match execution with
      | Hl_domain.Order_kind.Market_trigger -> true
      | Hl_domain.Order_kind.Limit_trigger -> false
    in
    let tpsl_str =
      match tpsl with
      | Hl_domain.Order_kind.Take_profit -> "tp"
      | Hl_domain.Order_kind.Stop_loss -> "sl"
    in
    Msgpack_wire.Map
      [ ( "trigger"
        , Msgpack_wire.Map
            [ ("isMarket", Msgpack_wire.Bool is_market)
            ; ("triggerPx", Msgpack_wire.String trig_px)
            ; ("tpsl", Msgpack_wire.String tpsl_str)
            ] )
      ]
;;

let order_intent_to_wire ~universe (intent : Hl_domain.Order_intent.t) =
  let open Core.Result.Let_syntax in
  let%bind spec =
    Hl_domain.Universe.resolve_coin universe intent.coin
    |> Core.Result.map_error ~f:(fun e -> Universe_error e)
  in
  let asset_int =
    Int64.of_int (Hl_domain.Asset_index.to_int (Hl_domain.Asset_spec.index spec))
  in
  let%bind px_str = wire_decimal (Hl_domain.Price.to_decimal intent.limit_price) in
  let%bind sz_str = wire_decimal (Hl_domain.Size.to_decimal intent.size) in
  let%map ot_wire = order_type_to_wire intent.order_kind in
  let base_fields =
    [ ("a", Msgpack_wire.Int asset_int)
    ; ("b", Msgpack_wire.Bool (Hl_domain.Side.is_buy intent.side))
    ; ("p", Msgpack_wire.String px_str)
    ; ("s", Msgpack_wire.String sz_str)
    ; ("r", Msgpack_wire.Bool (Hl_domain.Reduce_only.to_bool intent.reduce_only))
    ; ("t", ot_wire)
    ]
  in
  let all_fields =
    match intent.cloid with
    | None -> base_fields
    | Some c ->
      base_fields @ [ ("c", Msgpack_wire.String (Hl_domain.Cloid.to_string c)) ]
  in
  Msgpack_wire.Map all_fields
;;

let grouping_to_wire = function
  | Hl_domain.Grouping.Na -> Msgpack_wire.String "na"
  | Hl_domain.Grouping.Normal_tpsl -> Msgpack_wire.String "normalTpsl"
  | Hl_domain.Grouping.Position_tpsl -> Msgpack_wire.String "positionTpsl"
  | Hl_domain.Grouping.Priority p ->
    Msgpack_wire.Map [ ("p", Msgpack_wire.Int (Int64.of_int p)) ]
;;

let transfer_is_deposit = function
  | Hl_domain.Trading_action.Deposit -> true
  | Hl_domain.Trading_action.Withdraw -> false
;;

let agent_abstraction_wire = function
  | Hl_domain.Trading_action.Agent_disabled -> "i"
  | Hl_domain.Trading_action.Agent_unified_account -> "u"
  | Hl_domain.Trading_action.Agent_portfolio_margin -> "p"
;;

let user_abstraction_wire = function
  | Hl_domain.Trading_action.User_disabled -> "disabled"
  | Hl_domain.Trading_action.User_unified_account -> "unifiedAccount"
  | Hl_domain.Trading_action.User_portfolio_margin -> "portfolioMargin"
;;

let resolve_asset_int64 ~universe coin =
  let open Core.Result.Let_syntax in
  let%map spec =
    Hl_domain.Universe.resolve_coin universe coin
    |> Core.Result.map_error ~f:(fun e -> Universe_error e)
  in
  Int64.of_int (Hl_domain.Asset_index.to_int (Hl_domain.Asset_spec.index spec))
;;

let encode_l1_action ~universe ~account_scope action =
  let open Core.Result.Let_syntax in
  let vault_opt = Hl_domain.Account_scope.to_vault_address_opt account_scope in
  match action with
  | Hl_domain.Trading_action.Place_orders { orders; builder; grouping } ->
    let%map order_wires =
      Core.List.map orders ~f:(order_intent_to_wire ~universe) |> Core.Result.all
    in
    let base =
      [ ("type", Msgpack_wire.String "order")
      ; ("orders", Msgpack_wire.List order_wires)
      ; ("grouping", grouping_to_wire grouping)
      ]
    in
    let wire =
      match builder with
      | None -> base
      | Some b ->
        let b_wire =
          Msgpack_wire.Map
            [ ( "b"
              , Msgpack_wire.String
                  (Hl_crypto.Address.to_lower_hex (Hl_domain.Builder_fee.builder b)) )
            ; ("f", Msgpack_wire.Int (Int64.of_int (Hl_domain.Builder_fee.tenths_of_bps b)))
            ]
        in
        base @ [ ("builder", b_wire) ]
    in
    (Msgpack_wire.Map wire, vault_opt)
  | Hl_domain.Trading_action.Batch_modify modifies ->
    let%map modify_wires =
      Core.List.map modifies ~f:(fun m ->
        let oid_wire =
          match m.Hl_domain.Trading_action.target_oid with
          | Hl_domain.Order_id.Exchange_oid oid -> Msgpack_wire.Int oid
          | Hl_domain.Order_id.Client_oid c ->
            Msgpack_wire.String (Hl_domain.Cloid.to_string c)
        in
        let%map ow = order_intent_to_wire ~universe m.replacement in
        Msgpack_wire.Map [ ("oid", oid_wire); ("order", ow) ])
      |> Core.Result.all
    in
    ( Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "batchModify")
        ; ("modifies", Msgpack_wire.List modify_wires)
        ]
    , vault_opt )
  | Hl_domain.Trading_action.Cancel_orders cancels ->
    let%map cancel_wires =
      Core.List.map cancels ~f:(fun c ->
        let%map asset = resolve_asset_int64 ~universe c.Hl_domain.Trading_action.coin in
        Msgpack_wire.Map
          [ ("a", Msgpack_wire.Int asset); ("o", Msgpack_wire.Int c.oid) ])
      |> Core.Result.all
    in
    ( Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "cancel")
        ; ("cancels", Msgpack_wire.List cancel_wires)
        ]
    , vault_opt )
  | Hl_domain.Trading_action.Cancel_by_cloid cancels ->
    let%map cancel_wires =
      Core.List.map cancels ~f:(fun c ->
        let%map asset = resolve_asset_int64 ~universe c.Hl_domain.Trading_action.coin in
        Msgpack_wire.Map
          [ ("asset", Msgpack_wire.Int asset)
          ; ("cloid", Msgpack_wire.String (Hl_domain.Cloid.to_string c.cloid))
          ])
      |> Core.Result.all
    in
    ( Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "cancelByCloid")
        ; ("cancels", Msgpack_wire.List cancel_wires)
        ]
    , vault_opt )
  | Hl_domain.Trading_action.Schedule_cancel { cancel_time } ->
    let base = [ ("type", Msgpack_wire.String "scheduleCancel") ] in
    let wire =
      match cancel_time with
      | None -> base
      | Some ts ->
        base
        @ [ ("time", Msgpack_wire.Int (Hl_domain.Timestamp_ms.to_int64 ts)) ]
    in
    Ok (Msgpack_wire.Map wire, vault_opt)
  | Hl_domain.Trading_action.Update_leverage { coin; margin_mode; leverage } ->
    let%map asset = resolve_asset_int64 ~universe coin in
    ( Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "updateLeverage")
        ; ("asset", Msgpack_wire.Int asset)
        ; ("isCross", Msgpack_wire.Bool (Hl_domain.Margin_mode.is_cross margin_mode))
        ; ("leverage", Msgpack_wire.Int (Int64.of_int (Hl_domain.Leverage.to_int leverage)))
        ]
    , vault_opt )
  | Hl_domain.Trading_action.Update_isolated_margin { coin; delta_usd } ->
    let%bind asset = resolve_asset_int64 ~universe coin in
    let%map ntli =
      Hl_domain.Usd_amount.to_micro_usd delta_usd
      |> Core.Result.map_error ~f:(fun e ->
        match e with
        | Hl_domain.Usd_amount.Decimal_error de -> Decimal_error de
        | Hl_domain.Usd_amount.Negative_amount { amount } ->
          Decimal_error (Hl_domain.Decimal.Inexact_rounding { raw = Hl_domain.Decimal.to_string amount }))
    in
    ( Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "updateIsolatedMargin")
        ; ("asset", Msgpack_wire.Int asset)
        ; ("isBuy", Msgpack_wire.Bool true)
        ; ("ntli", Msgpack_wire.Int ntli)
        ]
    , vault_opt )
  | Hl_domain.Trading_action.Set_referrer { code } ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "setReferrer")
          ; ("code", Msgpack_wire.String (Hl_crypto.Utf8_text.to_string code))
          ]
      , None )
  | Hl_domain.Trading_action.Create_sub_account { name } ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "createSubAccount")
          ; ("name", Msgpack_wire.String (Hl_crypto.Utf8_text.to_string name))
          ]
      , None )
  | Hl_domain.Trading_action.Sub_account_transfer { sub_account_user; direction; micro_usd } ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "subAccountTransfer")
          ; ("subAccountUser", Msgpack_wire.String (Hl_crypto.Address.to_lower_hex sub_account_user))
          ; ("isDeposit", Msgpack_wire.Bool (transfer_is_deposit direction))
          ; ("usd", Msgpack_wire.Int micro_usd)
          ]
      , None )
  | Hl_domain.Trading_action.Sub_account_spot_transfer
      { sub_account_user; direction; token; amount } ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "subAccountSpotTransfer")
          ; ("subAccountUser", Msgpack_wire.String (Hl_crypto.Address.to_lower_hex sub_account_user))
          ; ("isDeposit", Msgpack_wire.Bool (transfer_is_deposit direction))
          ; ("token", Msgpack_wire.String (Hl_crypto.Utf8_text.to_string token))
          ; ("amount", Msgpack_wire.String (Hl_domain.Decimal.to_string amount))
          ]
      , None )
  | Hl_domain.Trading_action.Vault_transfer { vault_address; direction; micro_usd } ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "vaultTransfer")
          ; ("vaultAddress", Msgpack_wire.String (Hl_crypto.Address.to_lower_hex vault_address))
          ; ("isDeposit", Msgpack_wire.Bool (transfer_is_deposit direction))
          ; ("usd", Msgpack_wire.Int micro_usd)
          ]
      , None )
  | Hl_domain.Trading_action.Agent_enable_dex_abstraction ->
    Ok
      ( Msgpack_wire.Map [ ("type", Msgpack_wire.String "agentEnableDexAbstraction") ]
      , vault_opt )
  | Hl_domain.Trading_action.Agent_set_abstraction abs ->
    Ok
      ( Msgpack_wire.Map
          [ ("type", Msgpack_wire.String "agentSetAbstraction")
          ; ("abstraction", Msgpack_wire.String (agent_abstraction_wire abs))
          ]
      , vault_opt )
  | Hl_domain.Trading_action.Noop ->
    Ok (Msgpack_wire.Map [ ("type", Msgpack_wire.String "noop") ], vault_opt)
  | Hl_domain.Trading_action.Usd_transfer _
  | Hl_domain.Trading_action.Spot_transfer _
  | Hl_domain.Trading_action.Withdraw_from_bridge _
  | Hl_domain.Trading_action.Usd_class_transfer _
  | Hl_domain.Trading_action.Send_asset _
  | Hl_domain.Trading_action.Approve_agent _
  | Hl_domain.Trading_action.Approve_builder_fee _
  | Hl_domain.Trading_action.Token_delegate _
  | Hl_domain.Trading_action.User_dex_abstraction _
  | Hl_domain.Trading_action.User_set_abstraction _
  | Hl_domain.Trading_action.Convert_to_multi_sig_user _ ->
    Error
      (Eip712_error
         (Eip712.Field_type_mismatch { field_name = "l1_action_expected" }))
;;

let python_json_dumps_signers ~authorized_users ~threshold =
  let users_str =
    Core.List.map authorized_users ~f:(fun u ->
      "\"" ^ Hl_crypto.Address.to_lower_hex u ^ "\"")
    |> Core.String.concat ~sep:", "
  in
  Stdlib.Printf.sprintf
    "{\"authorizedUsers\": [%s], \"threshold\": %d}"
    users_str
    threshold
;;

let user_signed_spec ~env ~account_scope action =
  let chain = hyperliquid_chain_name env in
  let chain_field =
    { Eip712.name = "hyperliquidChain"
    ; field_type = Eip712.T_string
    ; value = Eip712.V_string chain
    }
  in
  let post_vault =
    match action with
    | Hl_domain.Trading_action.Usd_class_transfer _
    | Hl_domain.Trading_action.Send_asset _ -> None
    | _ -> Hl_domain.Account_scope.to_vault_address_opt account_scope
  in
  match action with
  | Hl_domain.Trading_action.Usd_transfer { destination; amount; time } ->
    let dst_s = Hl_crypto.Address.to_lower_hex destination in
    let amt_s = Hl_domain.Decimal.to_string amount in
    let t_i64 = Hl_domain.Timestamp_ms.to_int64 time in
    let fields =
      [ chain_field
      ; { name = "destination"; field_type = T_string; value = V_string dst_s }
      ; { name = "amount"; field_type = T_string; value = V_string amt_s }
      ; { name = "time"; field_type = T_uint64; value = V_uint64 t_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("destination", Msgpack_wire.String dst_s)
        ; ("amount", Msgpack_wire.String amt_s)
        ; ("time", Msgpack_wire.Int t_i64)
        ; ("type", Msgpack_wire.String "usdSend")
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:UsdSend", fields, wire, time, post_vault)
  | Hl_domain.Trading_action.Spot_transfer { destination; token; amount; time } ->
    let dst_s = Hl_crypto.Address.to_lower_hex destination in
    let tok_s = Hl_crypto.Utf8_text.to_string token in
    let amt_s = Hl_domain.Decimal.to_string amount in
    let t_i64 = Hl_domain.Timestamp_ms.to_int64 time in
    let fields =
      [ chain_field
      ; { name = "destination"; field_type = T_string; value = V_string dst_s }
      ; { name = "token"; field_type = T_string; value = V_string tok_s }
      ; { name = "amount"; field_type = T_string; value = V_string amt_s }
      ; { name = "time"; field_type = T_uint64; value = V_uint64 t_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("destination", Msgpack_wire.String dst_s)
        ; ("amount", Msgpack_wire.String amt_s)
        ; ("token", Msgpack_wire.String tok_s)
        ; ("time", Msgpack_wire.Int t_i64)
        ; ("type", Msgpack_wire.String "spotSend")
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:SpotSend", fields, wire, time, post_vault)
  | Hl_domain.Trading_action.Withdraw_from_bridge { destination; amount; time } ->
    let dst_s = Hl_crypto.Address.to_lower_hex destination in
    let amt_s = Hl_domain.Decimal.to_string amount in
    let t_i64 = Hl_domain.Timestamp_ms.to_int64 time in
    let fields =
      [ chain_field
      ; { name = "destination"; field_type = T_string; value = V_string dst_s }
      ; { name = "amount"; field_type = T_string; value = V_string amt_s }
      ; { name = "time"; field_type = T_uint64; value = V_uint64 t_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("destination", Msgpack_wire.String dst_s)
        ; ("amount", Msgpack_wire.String amt_s)
        ; ("time", Msgpack_wire.Int t_i64)
        ; ("type", Msgpack_wire.String "withdraw3")
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:Withdraw", fields, wire, time, post_vault)
  | Hl_domain.Trading_action.Usd_class_transfer
      { amount; direction; vault_address; nonce } ->
    let amt_base = Hl_domain.Decimal.to_string amount in
    let amt_s =
      match vault_address with
      | None -> amt_base
      | Some v -> amt_base ^ " subaccount:" ^ Hl_crypto.Address.to_lower_hex v
    in
    let to_perp =
      match direction with
      | Hl_domain.Trading_action.Spot_to_perp -> true
      | Hl_domain.Trading_action.Perp_to_spot -> false
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "amount"; field_type = T_string; value = V_string amt_s }
      ; { name = "toPerp"; field_type = T_bool; value = V_bool to_perp }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "usdClassTransfer")
        ; ("amount", Msgpack_wire.String amt_s)
        ; ("toPerp", Msgpack_wire.Bool to_perp)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:UsdClassTransfer", fields, wire, nonce, None)
  | Hl_domain.Trading_action.Send_asset
      { destination
      ; source_dex
      ; destination_dex
      ; token
      ; amount
      ; from_sub_account
      ; nonce
      } ->
    let dst_s = Hl_crypto.Address.to_lower_hex destination in
    let src_s = Hl_crypto.Utf8_text.to_string source_dex in
    let d_dex_s = Hl_crypto.Utf8_text.to_string destination_dex in
    let tok_s = Hl_crypto.Utf8_text.to_string token in
    let amt_s = Hl_domain.Decimal.to_string amount in
    let sub_s =
      match from_sub_account with
      | None -> ""
      | Some addr -> Hl_crypto.Address.to_lower_hex addr
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "destination"; field_type = T_string; value = V_string dst_s }
      ; { name = "sourceDex"; field_type = T_string; value = V_string src_s }
      ; { name = "destinationDex"; field_type = T_string; value = V_string d_dex_s }
      ; { name = "token"; field_type = T_string; value = V_string tok_s }
      ; { name = "amount"; field_type = T_string; value = V_string amt_s }
      ; { name = "fromSubAccount"; field_type = T_string; value = V_string sub_s }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "sendAsset")
        ; ("destination", Msgpack_wire.String dst_s)
        ; ("sourceDex", Msgpack_wire.String src_s)
        ; ("destinationDex", Msgpack_wire.String d_dex_s)
        ; ("token", Msgpack_wire.String tok_s)
        ; ("amount", Msgpack_wire.String amt_s)
        ; ("fromSubAccount", Msgpack_wire.String sub_s)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:SendAsset", fields, wire, nonce, None)
  | Hl_domain.Trading_action.Approve_agent { agent_address; agent_name; nonce } ->
    let agent_name_for_sign =
      match agent_name with
      | None -> ""
      | Some s -> Hl_crypto.Utf8_text.to_string s
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "agentAddress"
        ; field_type = T_address
        ; value = V_address agent_address
        }
      ; { name = "agentName"
        ; field_type = T_string
        ; value = V_string agent_name_for_sign
        }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let agent_addr_s =
      match Hl_crypto.Address.to_checksum_hex agent_address with
      | Ok s -> s
      | Error _ -> Hl_crypto.Address.to_lower_hex agent_address
    in
    let base_pairs =
      [ ("type", Msgpack_wire.String "approveAgent")
      ; ("agentAddress", Msgpack_wire.String agent_addr_s)
      ]
    in
    let with_name =
      match agent_name with
      | None -> base_pairs
      | Some _ ->
        base_pairs @ [ ("agentName", Msgpack_wire.String agent_name_for_sign) ]
    in
    let wire =
      Msgpack_wire.Map
        (with_name
         @ [ ("nonce", Msgpack_wire.Int n_i64)
           ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
           ; ("hyperliquidChain", Msgpack_wire.String chain)
           ])
    in
    Ok ("HyperliquidTransaction:ApproveAgent", fields, wire, nonce, post_vault)
  | Hl_domain.Trading_action.Approve_builder_fee { builder; max_fee_rate; nonce } ->
    let fee_s = Hl_crypto.Utf8_text.to_string max_fee_rate in
    let b_s = Hl_crypto.Address.to_lower_hex builder in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "maxFeeRate"; field_type = T_string; value = V_string fee_s }
      ; { name = "builder"; field_type = T_address; value = V_address builder }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("maxFeeRate", Msgpack_wire.String fee_s)
        ; ("builder", Msgpack_wire.String b_s)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("type", Msgpack_wire.String "approveBuilderFee")
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:ApproveBuilderFee", fields, wire, nonce, post_vault)
  | Hl_domain.Trading_action.Token_delegate
      { validator; wei; direction; nonce } ->
    let v_s = Hl_crypto.Address.to_lower_hex validator in
    let is_undel =
      match direction with
      | Hl_domain.Trading_action.Delegate -> false
      | Hl_domain.Trading_action.Undelegate -> true
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "validator"
        ; field_type = T_address
        ; value = V_address validator
        }
      ; { name = "wei"; field_type = T_uint64; value = V_uint64 wei }
      ; { name = "isUndelegate"; field_type = T_bool; value = V_bool is_undel }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("validator", Msgpack_wire.String v_s)
        ; ("wei", Msgpack_wire.Int wei)
        ; ("isUndelegate", Msgpack_wire.Bool is_undel)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("type", Msgpack_wire.String "tokenDelegate")
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:TokenDelegate", fields, wire, nonce, post_vault)
  | Hl_domain.Trading_action.User_dex_abstraction { user; toggle; nonce } ->
    let u_s = Hl_crypto.Address.to_lower_hex user in
    let enabled =
      match toggle with
      | Hl_domain.Trading_action.Enable -> true
      | Hl_domain.Trading_action.Disable -> false
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "user"; field_type = T_address; value = V_address user }
      ; { name = "enabled"; field_type = T_bool; value = V_bool enabled }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "userDexAbstraction")
        ; ("user", Msgpack_wire.String u_s)
        ; ("enabled", Msgpack_wire.Bool enabled)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:UserDexAbstraction", fields, wire, nonce, post_vault)
  | Hl_domain.Trading_action.User_set_abstraction { user; abstraction; nonce } ->
    let u_s = Hl_crypto.Address.to_lower_hex user in
    let abs_s = user_abstraction_wire abstraction in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "user"; field_type = T_address; value = V_address user }
      ; { name = "abstraction"; field_type = T_string; value = V_string abs_s }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "userSetAbstraction")
        ; ("user", Msgpack_wire.String u_s)
        ; ("abstraction", Msgpack_wire.String abs_s)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:UserSetAbstraction", fields, wire, nonce, post_vault)
  | Hl_domain.Trading_action.Convert_to_multi_sig_user
      { authorized_users; threshold; nonce } ->
    let sorted_users =
      Core.List.sort authorized_users ~compare:(fun a b ->
        Core.String.compare
          (Hl_crypto.Address.to_lower_hex a)
          (Hl_crypto.Address.to_lower_hex b))
    in
    let signers_s =
      python_json_dumps_signers ~authorized_users:sorted_users ~threshold
    in
    let n_i64 = Hl_domain.Timestamp_ms.to_int64 nonce in
    let fields =
      [ chain_field
      ; { name = "signers"; field_type = T_string; value = V_string signers_s }
      ; { name = "nonce"; field_type = T_uint64; value = V_uint64 n_i64 }
      ]
    in
    let wire =
      Msgpack_wire.Map
        [ ("type", Msgpack_wire.String "convertToMultiSigUser")
        ; ("signers", Msgpack_wire.String signers_s)
        ; ("nonce", Msgpack_wire.Int n_i64)
        ; ("signatureChainId", Msgpack_wire.String user_signed_chain_id_hex)
        ; ("hyperliquidChain", Msgpack_wire.String chain)
        ]
    in
    Ok ("HyperliquidTransaction:ConvertToMultiSigUser", fields, wire, nonce, post_vault)
  | _ ->
    Error
      (Eip712_error
         (Eip712.Field_type_mismatch { field_name = "user_signed_expected" }))
;;

let signature_to_yojson sig_ =
  `Assoc
    [ ("r", `String (Hl_crypto.Signature.r_minimal_0x_hex sig_))
    ; ("s", `String (Hl_crypto.Signature.s_minimal_0x_hex sig_))
    ; ("v", `Int (Hl_crypto.Signature.v_int sig_))
    ]
;;

let build_exchange_payload ~action_wire ~nonce ~signature ~vault_address ~expires_after =
  let nonce_json =
    let n = Hl_domain.Timestamp_ms.to_int64 nonce in
    match Core.Int64.to_int n with
    | Some i -> `Int i
    | None -> `Intlit (Core.Int64.to_string n)
  in
  let vault_json =
    match vault_address with
    | None -> `Null
    | Some addr -> `String (Hl_crypto.Address.to_lower_hex addr)
  in
  let expires_json =
    match expires_after with
    | None -> `Null
    | Some exp ->
      let n = Hl_domain.Timestamp_ms.to_int64 exp in
      (match Core.Int64.to_int n with
       | Some i -> `Int i
       | None -> `Intlit (Core.Int64.to_string n))
  in
  `Assoc
    [ ("action", Msgpack_wire.to_yojson action_wire)
    ; ("nonce", nonce_json)
    ; ("signature", signature_to_yojson signature)
    ; ("vaultAddress", vault_json)
    ; ("expiresAfter", expires_json)
    ]
;;

let sign_action ~env ~key ~universe ~account_scope ~nonce ~expires_after action =
  let open Core.Result.Let_syntax in
  match Hl_domain.Trading_action.signing_scheme action with
  | Hl_domain.Trading_action.L1_phantom_agent ->
    let%bind action_wire, hash_vault =
      encode_l1_action ~universe ~account_scope action
    in
    let%bind hash =
      action_hash ~action:action_wire ~vault_address:hash_vault ~nonce ~expires_after
    in
    let%bind digest = l1_signing_digest ~env ~action_hash:hash in
    let%map signature =
      Hl_crypto.Signature.sign key digest
      |> Core.Result.map_error ~f:(fun e -> Signature_error e)
    in
    let post_vault = Hl_domain.Account_scope.to_vault_address_opt account_scope in
    let json_payload =
      build_exchange_payload
        ~action_wire
        ~nonce
        ~signature
        ~vault_address:post_vault
        ~expires_after
    in
    { action_wire
    ; action_hash_opt = Some hash
    ; signing_digest = digest
    ; signature
    ; nonce
    ; vault_address = post_vault
    ; expires_after
    ; json_payload
    }
  | Hl_domain.Trading_action.User_eip712 ->
    let%bind primary_type, fields, action_wire, effective_nonce, post_vault =
      user_signed_spec ~env ~account_scope action
    in
    let%bind digest =
      Eip712.signing_digest ~domain:user_signed_domain ~primary_type ~fields
      |> Core.Result.map_error ~f:(fun e -> Eip712_error e)
    in
    let%map signature =
      Hl_crypto.Signature.sign key digest
      |> Core.Result.map_error ~f:(fun e -> Signature_error e)
    in
    let json_payload =
      build_exchange_payload
        ~action_wire
        ~nonce:effective_nonce
        ~signature
        ~vault_address:post_vault
        ~expires_after
    in
    { action_wire
    ; action_hash_opt = None
    ; signing_digest = digest
    ; signature
    ; nonce = effective_nonce
    ; vault_address = post_vault
    ; expires_after
    ; json_payload
    }
;;

let recover_l1_signer ~env ~action ~vault_address ~nonce ~expires_after ~signature =
  let open Core.Result.Let_syntax in
  let%bind hash = action_hash ~action ~vault_address ~nonce ~expires_after in
  let%bind digest = l1_signing_digest ~env ~action_hash:hash in
  Hl_crypto.Signature.recover_address ~digest signature
  |> Core.Result.map_error ~f:(fun e -> Signature_error e)
;;

let exchange_response_status json =
  match Yojson.Safe.Util.member "status" json with
  | `String "ok" -> Ok (Yojson.Safe.to_string json)
  | `String status ->
    let resp = Yojson.Safe.to_string (Yojson.Safe.Util.member "response" json) in
    Error (Stdlib.Printf.sprintf "Exchange status=%s: %s" status resp)
  | _ -> Error ("Unexpected exchange response: " ^ Yojson.Safe.to_string json)
;;
