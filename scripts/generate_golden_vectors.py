#!/usr/bin/env python3
"""Generate deterministic golden request/response vectors from the official
Hyperliquid Python SDK for empirical OCaml parity verification."""

import json
import os
from unittest.mock import patch

import msgpack
from eth_account import Account
from eth_account.messages import encode_typed_data
from eth_utils import keccak

import hyperliquid.exchange as hl_exchange
from hyperliquid.exchange import Exchange
from hyperliquid.info import Info
from hyperliquid.utils.constants import MAINNET_API_URL, TESTNET_API_URL
from hyperliquid.utils.signing import (
    action_hash,
    construct_phantom_agent,
    l1_payload,
    user_signed_payload,
)
from hyperliquid.utils.types import Cloid

FIXED_PRIVKEY = "0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
OTHER_ADDR = "0x1111111111111111111111111111111111111111"
VAULT_ADDR = "0x2222222222222222222222222222222222222222"
SUB_ADDR = "0x3333333333333333333333333333333333333333"
FIXED_NONCE = 1700000000000
FIXED_EXPIRES = 1700000060000

MOCK_META = {
    "universe": [
        {"name": "BTC", "szDecimals": 5, "maxLeverage": 50, "onlyIsolated": False},
        {"name": "ETH", "szDecimals": 4, "maxLeverage": 50, "onlyIsolated": False},
        {"name": "SOL", "szDecimals": 2, "maxLeverage": 20, "onlyIsolated": False},
    ]
}

MOCK_SPOT_META = {
    "tokens": [
        {
            "name": "USDC",
            "szDecimals": 8,
            "weiDecimals": 8,
            "index": 0,
            "tokenId": "0x6d1e7cde53ba9467b783cb7c530ce054",
            "isCanonical": True,
            "evmContract": None,
            "fullName": None,
        },
        {
            "name": "PURR",
            "szDecimals": 0,
            "weiDecimals": 5,
            "index": 1,
            "tokenId": "0xc1fb593aeff202f3b99970f52e7e67e2",
            "isCanonical": True,
            "evmContract": None,
            "fullName": None,
        },
    ],
    "universe": [
        {"name": "PURR/USDC", "tokens": [1, 0], "index": 0, "isCanonical": True}
    ],
}


def eip712_digest(typed_data_dict) -> str:
    signable = encode_typed_data(full_message=typed_data_dict)
    return "0x" + keccak(b"\x19\x01" + signable.header + signable.body).hex()


def make_exchange(is_mainnet=True, vault_address=None, expires_after=None):
    wallet = Account.from_key(FIXED_PRIVKEY)
    base_url = MAINNET_API_URL if is_mainnet else TESTNET_API_URL
    ex = Exchange(
        wallet=wallet,
        base_url=base_url,
        meta=MOCK_META,
        spot_meta=MOCK_SPOT_META,
        vault_address=vault_address,
    )
    ex.set_expires_after(expires_after)
    return ex


def capture_exchange(name, fn, is_mainnet=True, vault_address=None, expires_after=None):
    ex = make_exchange(
        is_mainnet=is_mainnet,
        vault_address=vault_address,
        expires_after=expires_after,
    )
    captured = {}

    def fake_post(url_path, payload=None):
        captured["url_path"] = url_path
        captured["payload"] = payload
        return {"status": "ok", "response": {"type": "default"}}

    with patch.object(ex, "post", side_effect=fake_post), patch(
        "hyperliquid.exchange.get_timestamp_ms", return_value=FIXED_NONCE
    ):
        fn(ex)

    payload = captured["payload"]
    action = payload["action"]
    nonce = payload["nonce"]

    # Determine if L1 or user-signed
    is_user_signed = "signatureChainId" in action
    if not is_user_signed:
        hash_vault = (
            None
            if action["type"]
            in [
                "setReferrer",
                "createSubAccount",
                "subAccountTransfer",
                "subAccountSpotTransfer",
                "vaultTransfer",
            ]
            else vault_address
        )
        msgpack_hex = msgpack.packb(action).hex()
        ah = action_hash(action, hash_vault, nonce, expires_after)
        pa = construct_phantom_agent(ah, is_mainnet)
        digest = eip712_digest(l1_payload(pa))
        ah_hex = "0x" + ah.hex()
    else:
        msgpack_hex = None
        ah_hex = None
        digest = None  # Computed per user-signed type below if needed

    return {
        "name": name,
        "scheme": "user_signed" if is_user_signed else "l1",
        "is_mainnet": is_mainnet,
        "vault_address": vault_address,
        "expires_after": expires_after,
        "nonce": nonce,
        "msgpack_hex": msgpack_hex,
        "action_hash": ah_hex,
        "signing_digest": digest,
        "payload": payload,
    }


def capture_info(name, fn):
    info = Info(
        base_url=MAINNET_API_URL,
        skip_ws=True,
        meta=MOCK_META,
        spot_meta=MOCK_SPOT_META,
    )
    captured = {}

    def fake_post(url_path, payload=None):
        captured["url_path"] = url_path
        captured["payload"] = payload
        return {}

    with patch.object(info, "post", side_effect=fake_post):
        fn(info)

    return {"name": name, "url_path": captured["url_path"], "payload": captured["payload"]}


def main():
    wallet = Account.from_key(FIXED_PRIVKEY)
    cloid1 = Cloid.from_int(1)
    cloid2 = Cloid.from_str("0x1234567890abcdef1234567890abcdef")

    exchange_vectors = [
        capture_exchange(
            "order_limit_gtc",
            lambda ex: ex.order(
                "BTC",
                True,
                0.001,
                50000.0,
                {"limit": {"tif": "Gtc"}},
                reduce_only=False,
                cloid=cloid1,
            ),
        ),
        capture_exchange(
            "order_limit_alo_testnet",
            lambda ex: ex.order(
                "ETH",
                False,
                1.25,
                3200.5,
                {"limit": {"tif": "Alo"}},
                reduce_only=True,
                cloid=None,
            ),
            is_mainnet=False,
        ),
        capture_exchange(
            "order_trigger_tp_market_with_builder",
            lambda ex: ex.order(
                "SOL",
                False,
                10.0,
                180.0,
                {"trigger": {"triggerPx": 175.5, "isMarket": True, "tpsl": "tp"}},
                reduce_only=True,
                builder={"b": OTHER_ADDR, "f": 10},
            ),
        ),
        capture_exchange(
            "order_trigger_sl_limit_vault_expires",
            lambda ex: ex.order(
                "BTC",
                False,
                0.01,
                45000.0,
                {"trigger": {"triggerPx": 45500.0, "isMarket": False, "tpsl": "sl"}},
                reduce_only=True,
                cloid=cloid2,
            ),
            vault_address=VAULT_ADDR,
            expires_after=FIXED_EXPIRES,
        ),
        capture_exchange(
            "bulk_orders_normal_tpsl",
            lambda ex: ex.bulk_orders(
                [
                    {
                        "coin": "BTC",
                        "is_buy": True,
                        "sz": 0.01,
                        "limit_px": 50000.0,
                        "order_type": {"limit": {"tif": "Gtc"}},
                        "reduce_only": False,
                    },
                    {
                        "coin": "BTC",
                        "is_buy": False,
                        "sz": 0.01,
                        "limit_px": 55000.0,
                        "order_type": {
                            "trigger": {"triggerPx": 55000.0, "isMarket": True, "tpsl": "tp"}
                        },
                        "reduce_only": True,
                    },
                ],
                grouping="normalTpsl",
            ),
        ),
        capture_exchange(
            "modify_order_by_oid",
            lambda ex: ex.modify_order(
                123456789,
                "BTC",
                True,
                0.002,
                50100.0,
                {"limit": {"tif": "Gtc"}},
                reduce_only=False,
                cloid=cloid1,
            ),
        ),
        capture_exchange(
            "modify_order_by_cloid",
            lambda ex: ex.modify_order(
                cloid2,
                "ETH",
                False,
                0.5,
                3100.0,
                {"limit": {"tif": "Ioc"}},
                reduce_only=True,
            ),
        ),
        capture_exchange(
            "market_open_with_px",
            lambda ex: ex.market_open("BTC", True, 0.005, px=50000.0, slippage=0.05),
        ),
        capture_exchange("cancel", lambda ex: ex.cancel("BTC", 987654321)),
        capture_exchange("cancel_by_cloid", lambda ex: ex.cancel_by_cloid("ETH", cloid1)),
        capture_exchange("schedule_cancel_set", lambda ex: ex.schedule_cancel(1700000120000)),
        capture_exchange("schedule_cancel_clear", lambda ex: ex.schedule_cancel(None)),
        capture_exchange("update_leverage_cross", lambda ex: ex.update_leverage(20, "BTC", is_cross=True)),
        capture_exchange("update_leverage_isolated", lambda ex: ex.update_leverage(5, "SOL", is_cross=False)),
        capture_exchange("update_isolated_margin_add", lambda ex: ex.update_isolated_margin(25.5, "BTC")),
        capture_exchange("update_isolated_margin_remove", lambda ex: ex.update_isolated_margin(-10.25, "BTC")),
        capture_exchange("set_referrer", lambda ex: ex.set_referrer("HYPERCODE")),
        capture_exchange("create_sub_account", lambda ex: ex.create_sub_account("alpha-sub")),
        capture_exchange("sub_account_transfer", lambda ex: ex.sub_account_transfer(SUB_ADDR, True, 1000000)),
        capture_exchange("sub_account_spot_transfer", lambda ex: ex.sub_account_spot_transfer(SUB_ADDR, False, "USDC", 12.5)),
        capture_exchange("vault_usd_transfer", lambda ex: ex.vault_usd_transfer(VAULT_ADDR, True, 5000000)),
        capture_exchange("agent_enable_dex_abstraction", lambda ex: ex.agent_enable_dex_abstraction()),
        capture_exchange("agent_set_abstraction", lambda ex: ex.agent_set_abstraction("u")),
        capture_exchange("noop", lambda ex: ex.noop(FIXED_NONCE)),
        # User-signed actions
        capture_exchange("usd_transfer", lambda ex: ex.usd_transfer(100.5, OTHER_ADDR)),
        capture_exchange("spot_transfer", lambda ex: ex.spot_transfer(25.25, OTHER_ADDR, "PURR:0x1234")),
        capture_exchange("withdraw_from_bridge", lambda ex: ex.withdraw_from_bridge(50.25, OTHER_ADDR)),
        capture_exchange("usd_class_transfer_to_perp", lambda ex: ex.usd_class_transfer(10.5, True)),
        capture_exchange(
            "usd_class_transfer_with_vault",
            lambda ex: ex.usd_class_transfer(10.5, False),
            vault_address=VAULT_ADDR,
        ),
        capture_exchange(
            "send_asset",
            lambda ex: ex.send_asset(OTHER_ADDR, "", "spot", "USDC", 42.75),
            vault_address=SUB_ADDR,
        ),
        capture_exchange("approve_builder_fee", lambda ex: ex.approve_builder_fee(OTHER_ADDR, "0.01%")),
        capture_exchange("token_delegate", lambda ex: ex.token_delegate(OTHER_ADDR, 100000000, False)),
        capture_exchange("user_dex_abstraction", lambda ex: ex.user_dex_abstraction(OTHER_ADDR, True)),
        capture_exchange("user_set_abstraction", lambda ex: ex.user_set_abstraction(OTHER_ADDR, "unifiedAccount")),
        capture_exchange(
            "convert_to_multi_sig_user",
            lambda ex: ex.convert_to_multi_sig_user([SUB_ADDR, OTHER_ADDR], 2),
        ),
    ]

    # Deterministic approve_agent vectors (with fixed agent key)
    agent_wallet = Account.from_key("0xabcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789")
    for label, name_arg in [("approve_agent_named", "bot-1"), ("approve_agent_unnamed", None)]:
        with patch("hyperliquid.exchange.secrets.token_hex", return_value="abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789"):
            vec = capture_exchange(label, lambda ex, na=name_arg: ex.approve_agent(na))
            exchange_vectors.append(vec)

    info_vectors = [
        capture_info("meta", lambda i: i.meta()),
        capture_info("meta_and_asset_ctxs", lambda i: i.meta_and_asset_ctxs()),
        capture_info("spot_meta", lambda i: i.spot_meta()),
        capture_info("spot_meta_and_asset_ctxs", lambda i: i.spot_meta_and_asset_ctxs()),
        capture_info("perp_dexs", lambda i: i.perp_dexs()),
        capture_info("all_mids", lambda i: i.all_mids()),
        capture_info("l2_snapshot", lambda i: i.l2_snapshot("BTC")),
        capture_info("candles_snapshot", lambda i: i.candles_snapshot("ETH", "1h", 1700000000000, 1700003600000)),
        capture_info("funding_history", lambda i: i.funding_history("BTC", 1700000000000, 1700003600000)),
        capture_info("user_state", lambda i: i.user_state(OTHER_ADDR)),
        capture_info("spot_user_state", lambda i: i.spot_user_state(OTHER_ADDR)),
        capture_info("open_orders", lambda i: i.open_orders(OTHER_ADDR)),
        capture_info("frontend_open_orders", lambda i: i.frontend_open_orders(OTHER_ADDR)),
        capture_info("user_fills", lambda i: i.user_fills(OTHER_ADDR)),
        capture_info("user_fills_by_time", lambda i: i.user_fills_by_time(OTHER_ADDR, 1700000000000, 1700003600000, True)),
        capture_info("user_funding_history", lambda i: i.user_funding_history(OTHER_ADDR, 1700000000000)),
        capture_info("user_fees", lambda i: i.user_fees(OTHER_ADDR)),
        capture_info("query_order_by_oid", lambda i: i.query_order_by_oid(OTHER_ADDR, 555)),
        capture_info("query_order_by_cloid", lambda i: i.query_order_by_cloid(OTHER_ADDR, cloid1)),
        capture_info("historical_orders", lambda i: i.historical_orders(OTHER_ADDR)),
        capture_info("user_non_funding_ledger_updates", lambda i: i.user_non_funding_ledger_updates(OTHER_ADDR, 1700000000000)),
        capture_info("portfolio", lambda i: i.portfolio(OTHER_ADDR)),
        capture_info("user_twap_slice_fills", lambda i: i.user_twap_slice_fills(OTHER_ADDR)),
        capture_info("user_vault_equities", lambda i: i.user_vault_equities(OTHER_ADDR)),
        capture_info("user_role", lambda i: i.user_role(OTHER_ADDR)),
        capture_info("user_rate_limit", lambda i: i.user_rate_limit(OTHER_ADDR)),
        capture_info("user_staking_summary", lambda i: i.user_staking_summary(OTHER_ADDR)),
        capture_info("user_staking_delegations", lambda i: i.user_staking_delegations(OTHER_ADDR)),
        capture_info("user_staking_rewards", lambda i: i.user_staking_rewards(OTHER_ADDR)),
        capture_info("delegator_history", lambda i: i.delegator_history(OTHER_ADDR)),
        capture_info("query_referral_state", lambda i: i.query_referral_state(OTHER_ADDR)),
        capture_info("query_sub_accounts", lambda i: i.query_sub_accounts(OTHER_ADDR)),
        capture_info("extra_agents", lambda i: i.extra_agents(OTHER_ADDR)),
        capture_info("query_user_dex_abstraction_state", lambda i: i.query_user_dex_abstraction_state(OTHER_ADDR)),
        capture_info("query_user_abstraction_state", lambda i: i.query_user_abstraction_state(OTHER_ADDR)),
    ]

    ex_slip = make_exchange()
    slippage_checks = [
        {
            "coin": "BTC",
            "is_buy": True,
            "slippage": 0.05,
            "px": 50000.0,
            "expected": ex_slip._slippage_price("BTC", True, 0.05, 50000.0),
        },
        {
            "coin": "ETH",
            "is_buy": False,
            "slippage": 0.05,
            "px": 3214.56,
            "expected": ex_slip._slippage_price("ETH", False, 0.05, 3214.56),
        },
        {
            "coin": "SOL",
            "is_buy": True,
            "slippage": 0.025,
            "px": 142.37,
            "expected": ex_slip._slippage_price("SOL", True, 0.025, 142.37),
        },
    ]

    out = {
        "private_key": FIXED_PRIVKEY,
        "wallet_address": wallet.address,
        "other_address": OTHER_ADDR,
        "vault_address": VAULT_ADDR,
        "sub_address": SUB_ADDR,
        "agent_address": agent_wallet.address,
        "meta": MOCK_META,
        "spot_meta": MOCK_SPOT_META,
        "exchange_vectors": exchange_vectors,
        "info_vectors": info_vectors,
        "slippage_checks": slippage_checks,
    }

    os.makedirs("test/golden", exist_ok=True)
    with open("test/golden/vectors.json", "w", encoding="utf-8") as f:
        json.dump(out, f, indent=2)
    print(
        f"Generated {len(exchange_vectors)} exchange vectors, "
        f"{len(info_vectors)} info vectors, {len(slippage_checks)} slippage checks."
    )


if __name__ == "__main__":
    main()
