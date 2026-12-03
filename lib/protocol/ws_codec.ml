let encode_ping = `Assoc [ ("method", `String "ping") ]

let encode_subscription = function
  | Hl_domain.Ws_subscription.All_mids -> `Assoc [ ("type", `String "allMids") ]
  | Hl_domain.Ws_subscription.Bbo { coin } ->
    `Assoc
      [ ("type", `String "bbo")
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ]
  | Hl_domain.Ws_subscription.L2_book { coin } ->
    `Assoc
      [ ("type", `String "l2Book")
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ]
  | Hl_domain.Ws_subscription.Trades { coin } ->
    `Assoc
      [ ("type", `String "trades")
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ]
  | Hl_domain.Ws_subscription.Candle { coin; interval } ->
    `Assoc
      [ ("type", `String "candle")
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ; ("interval", `String (Hl_domain.Candle_interval.to_string interval))
      ]
  | Hl_domain.Ws_subscription.User_events { user } ->
    `Assoc
      [ ("type", `String "userEvents")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.User_fills { user } ->
    `Assoc
      [ ("type", `String "userFills")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.Order_updates { user } ->
    `Assoc
      [ ("type", `String "orderUpdates")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.User_fundings { user } ->
    `Assoc
      [ ("type", `String "userFundings")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.User_non_funding_ledger_updates { user } ->
    `Assoc
      [ ("type", `String "userNonFundingLedgerUpdates")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.Web_data2 { user } ->
    `Assoc
      [ ("type", `String "webData2")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ]
  | Hl_domain.Ws_subscription.Active_asset_ctx { coin } ->
    `Assoc
      [ ("type", `String "activeAssetCtx")
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ]
  | Hl_domain.Ws_subscription.Active_asset_data { user; coin } ->
    `Assoc
      [ ("type", `String "activeAssetData")
      ; ("user", `String (Hl_crypto.Address.to_lower_hex user))
      ; ("coin", `String (Hl_domain.Coin.to_string coin))
      ]
;;

let encode_subscribe sub =
  `Assoc
    [ ("method", `String "subscribe")
    ; ("subscription", encode_subscription sub)
    ]
;;

let encode_unsubscribe sub =
  `Assoc
    [ ("method", `String "unsubscribe")
    ; ("subscription", encode_subscription sub)
    ]
;;

let decode_message raw =
  match Core.String.equal (Core.String.strip raw) "Websocket connection established." with
  | true -> Ok Hl_domain.Ws_event.Connection_established
  | false ->
    let open Core.Result.Let_syntax in
    let%bind json = Info_codec.parse_json raw in
    (match Yojson.Safe.Util.member "channel" json with
     | `String "pong" -> Ok Hl_domain.Ws_event.Pong
     | `String "subscriptionResponse" ->
       Ok (Hl_domain.Ws_event.Subscription_response { channel = "subscriptionResponse" })
     | `String "allMids" ->
       let data = Yojson.Safe.Util.member "data" json in
       let mids_json = Yojson.Safe.Util.member "mids" data in
       let%map mids = Info_codec.decode_all_mids mids_json in
       Hl_domain.Ws_event.All_mids mids
     | `String "l2Book" ->
       let data = Yojson.Safe.Util.member "data" json in
       let%map book = Info_codec.decode_l2_book data in
       Hl_domain.Ws_event.L2_book book
     | `String ch ->
       let data = Yojson.Safe.Util.member "data" json in
       Ok
         (Hl_domain.Ws_event.Channel_payload
            { channel = ch; summary = Yojson.Safe.to_string data })
     | _ ->
       Error
         (Info_codec.Unexpected_json_shape
            { field = "channel"; detail = "missing channel string" }))
;;
