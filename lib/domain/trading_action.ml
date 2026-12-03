type transfer_direction =
  | Deposit
  | Withdraw

type usd_class_direction =
  | Spot_to_perp
  | Perp_to_spot

type delegation_direction =
  | Delegate
  | Undelegate

type feature_toggle =
  | Enable
  | Disable

type agent_abstraction =
  | Agent_disabled
  | Agent_unified_account
  | Agent_portfolio_margin

type user_abstraction =
  | User_disabled
  | User_unified_account
  | User_portfolio_margin

type modify_spec =
  { target_oid : Order_id.t
  ; replacement : Order_intent.t
  }

type cancel_spec =
  { coin : Coin.t
  ; oid : int64
  }

type cancel_cloid_spec =
  { coin : Coin.t
  ; cloid : Cloid.t
  }

type t =
  | Place_orders of
      { orders : Order_intent.t list
      ; builder : Builder_fee.t option
      ; grouping : Grouping.t
      }
  | Batch_modify of modify_spec list
  | Cancel_orders of cancel_spec list
  | Cancel_by_cloid of cancel_cloid_spec list
  | Schedule_cancel of { cancel_time : Timestamp_ms.t option }
  | Update_leverage of
      { coin : Coin.t
      ; margin_mode : Margin_mode.t
      ; leverage : Leverage.t
      }
  | Update_isolated_margin of
      { coin : Coin.t
      ; delta_usd : Usd_amount.t
      }
  | Set_referrer of { code : Hl_crypto.Utf8_text.t }
  | Create_sub_account of { name : Hl_crypto.Utf8_text.t }
  | Sub_account_transfer of
      { sub_account_user : Hl_crypto.Address.t
      ; direction : transfer_direction
      ; micro_usd : int64
      }
  | Sub_account_spot_transfer of
      { sub_account_user : Hl_crypto.Address.t
      ; direction : transfer_direction
      ; token : Hl_crypto.Utf8_text.t
      ; amount : Decimal.t
      }
  | Vault_transfer of
      { vault_address : Hl_crypto.Address.t
      ; direction : transfer_direction
      ; micro_usd : int64
      }
  | Agent_enable_dex_abstraction
  | Agent_set_abstraction of agent_abstraction
  | Noop
  | Usd_transfer of
      { destination : Hl_crypto.Address.t
      ; amount : Decimal.t
      ; time : Timestamp_ms.t
      }
  | Spot_transfer of
      { destination : Hl_crypto.Address.t
      ; token : Hl_crypto.Utf8_text.t
      ; amount : Decimal.t
      ; time : Timestamp_ms.t
      }
  | Withdraw_from_bridge of
      { destination : Hl_crypto.Address.t
      ; amount : Decimal.t
      ; time : Timestamp_ms.t
      }
  | Usd_class_transfer of
      { amount : Decimal.t
      ; direction : usd_class_direction
      ; vault_address : Hl_crypto.Address.t option
      ; nonce : Timestamp_ms.t
      }
  | Send_asset of
      { destination : Hl_crypto.Address.t
      ; source_dex : Hl_crypto.Utf8_text.t
      ; destination_dex : Hl_crypto.Utf8_text.t
      ; token : Hl_crypto.Utf8_text.t
      ; amount : Decimal.t
      ; from_sub_account : Hl_crypto.Address.t option
      ; nonce : Timestamp_ms.t
      }
  | Approve_agent of
      { agent_address : Hl_crypto.Address.t
      ; agent_name : Hl_crypto.Utf8_text.t option
      ; nonce : Timestamp_ms.t
      }
  | Approve_builder_fee of
      { builder : Hl_crypto.Address.t
      ; max_fee_rate : Hl_crypto.Utf8_text.t
      ; nonce : Timestamp_ms.t
      }
  | Token_delegate of
      { validator : Hl_crypto.Address.t
      ; wei : int64
      ; direction : delegation_direction
      ; nonce : Timestamp_ms.t
      }
  | User_dex_abstraction of
      { user : Hl_crypto.Address.t
      ; toggle : feature_toggle
      ; nonce : Timestamp_ms.t
      }
  | User_set_abstraction of
      { user : Hl_crypto.Address.t
      ; abstraction : user_abstraction
      ; nonce : Timestamp_ms.t
      }
  | Convert_to_multi_sig_user of
      { authorized_users : Hl_crypto.Address.t list
      ; threshold : int
      ; nonce : Timestamp_ms.t
      }

type signing_scheme =
  | L1_phantom_agent
  | User_eip712

let signing_scheme = function
  | Place_orders _
  | Batch_modify _
  | Cancel_orders _
  | Cancel_by_cloid _
  | Schedule_cancel _
  | Update_leverage _
  | Update_isolated_margin _
  | Set_referrer _
  | Create_sub_account _
  | Sub_account_transfer _
  | Sub_account_spot_transfer _
  | Vault_transfer _
  | Agent_enable_dex_abstraction
  | Agent_set_abstraction _
  | Noop -> L1_phantom_agent
  | Usd_transfer _
  | Spot_transfer _
  | Withdraw_from_bridge _
  | Usd_class_transfer _
  | Send_asset _
  | Approve_agent _
  | Approve_builder_fee _
  | Token_delegate _
  | User_dex_abstraction _
  | User_set_abstraction _
  | Convert_to_multi_sig_user _ -> User_eip712
;;

let pp fmt = function
  | Place_orders { orders; _ } ->
    Stdlib.Format.fprintf fmt "Place_orders(%d)" (Core.List.length orders)
  | Batch_modify ms ->
    Stdlib.Format.fprintf fmt "Batch_modify(%d)" (Core.List.length ms)
  | Cancel_orders cs ->
    Stdlib.Format.fprintf fmt "Cancel_orders(%d)" (Core.List.length cs)
  | Cancel_by_cloid cs ->
    Stdlib.Format.fprintf fmt "Cancel_by_cloid(%d)" (Core.List.length cs)
  | Schedule_cancel { cancel_time = None } ->
    Stdlib.Format.pp_print_string fmt "Schedule_cancel(clear)"
  | Schedule_cancel { cancel_time = Some ts } ->
    Stdlib.Format.fprintf fmt "Schedule_cancel(%a)" Timestamp_ms.pp ts
  | Update_leverage { coin; margin_mode; leverage } ->
    Stdlib.Format.fprintf
      fmt
      "Update_leverage(%a, %a, %a)"
      Coin.pp
      coin
      Margin_mode.pp
      margin_mode
      Leverage.pp
      leverage
  | Update_isolated_margin { coin; delta_usd } ->
    Stdlib.Format.fprintf
      fmt
      "Update_isolated_margin(%a, %a)"
      Coin.pp
      coin
      Usd_amount.pp
      delta_usd
  | Set_referrer { code } ->
    Stdlib.Format.fprintf fmt "Set_referrer(%a)" Hl_crypto.Utf8_text.pp code
  | Create_sub_account { name } ->
    Stdlib.Format.fprintf fmt "Create_sub_account(%a)" Hl_crypto.Utf8_text.pp name
  | Sub_account_transfer _ -> Stdlib.Format.pp_print_string fmt "Sub_account_transfer"
  | Sub_account_spot_transfer _ ->
    Stdlib.Format.pp_print_string fmt "Sub_account_spot_transfer"
  | Vault_transfer _ -> Stdlib.Format.pp_print_string fmt "Vault_transfer"
  | Agent_enable_dex_abstraction ->
    Stdlib.Format.pp_print_string fmt "Agent_enable_dex_abstraction"
  | Agent_set_abstraction _ ->
    Stdlib.Format.pp_print_string fmt "Agent_set_abstraction"
  | Noop -> Stdlib.Format.pp_print_string fmt "Noop"
  | Usd_transfer { destination; amount; _ } ->
    Stdlib.Format.fprintf
      fmt
      "Usd_transfer(%a -> %a)"
      Decimal.pp
      amount
      Hl_crypto.Address.pp
      destination
  | Spot_transfer { destination; amount; _ } ->
    Stdlib.Format.fprintf
      fmt
      "Spot_transfer(%a -> %a)"
      Decimal.pp
      amount
      Hl_crypto.Address.pp
      destination
  | Withdraw_from_bridge { destination; amount; _ } ->
    Stdlib.Format.fprintf
      fmt
      "Withdraw_from_bridge(%a -> %a)"
      Decimal.pp
      amount
      Hl_crypto.Address.pp
      destination
  | Usd_class_transfer { amount; _ } ->
    Stdlib.Format.fprintf fmt "Usd_class_transfer(%a)" Decimal.pp amount
  | Send_asset { amount; _ } ->
    Stdlib.Format.fprintf fmt "Send_asset(%a)" Decimal.pp amount
  | Approve_agent { agent_address; _ } ->
    Stdlib.Format.fprintf fmt "Approve_agent(%a)" Hl_crypto.Address.pp agent_address
  | Approve_builder_fee { builder; _ } ->
    Stdlib.Format.fprintf fmt "Approve_builder_fee(%a)" Hl_crypto.Address.pp builder
  | Token_delegate { validator; _ } ->
    Stdlib.Format.fprintf fmt "Token_delegate(%a)" Hl_crypto.Address.pp validator
  | User_dex_abstraction { user; _ } ->
    Stdlib.Format.fprintf fmt "User_dex_abstraction(%a)" Hl_crypto.Address.pp user
  | User_set_abstraction { user; _ } ->
    Stdlib.Format.fprintf fmt "User_set_abstraction(%a)" Hl_crypto.Address.pp user
  | Convert_to_multi_sig_user { threshold; _ } ->
    Stdlib.Format.fprintf fmt "Convert_to_multi_sig_user(threshold=%d)" threshold
;;
