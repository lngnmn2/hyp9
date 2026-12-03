(** Closed Initial Algebra of Hyperliquid Exchange trading & account actions.

    {b Representation Invariant (RI):} Every action constructor carries validated
    domain types ([Order_intent.t], [Coin.t], [Leverage.t], [Address.t],
    [Usd_amount.t], [Timestamp_ms.t]). Boolean flags are eliminated in favor of
    explicit sum types ([transfer_direction], [usd_class_direction],
    [delegation_direction], [feature_toggle]).

    {b Abstraction Function (AF):} Pure intent describing a single L1 or
    user-signed Exchange operation before wire serialization, signing, and
    network execution. *)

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

val signing_scheme : t -> signing_scheme
val pp : Stdlib.Format.formatter -> t -> unit
