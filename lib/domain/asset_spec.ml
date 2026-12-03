type margin_policy =
  | Cross_and_isolated
  | Isolated_only

type t =
  { coin : Coin.t
  ; index : Asset_index.t
  ; sz_decimals : int
  ; max_leverage : Leverage.t option
  ; margin_policy : margin_policy
  }

type error =
  | Invalid_sz_decimals of { sz_decimals : int }
  | Invalid_leverage of Leverage.error

let pp_error fmt = function
  | Invalid_sz_decimals { sz_decimals } ->
    Stdlib.Format.fprintf
      fmt
      "sz_decimals must be between 0 and 8, got %d"
      sz_decimals
  | Invalid_leverage e -> Leverage.pp_error fmt e
;;

let create ~coin ~index ~sz_decimals ~max_leverage ~margin_policy =
  match sz_decimals < 0 || sz_decimals > 8 with
  | true -> Error (Invalid_sz_decimals { sz_decimals })
  | false -> Ok { coin; index; sz_decimals; max_leverage; margin_policy }
;;

let coin t = t.coin
let index t = t.index
let sz_decimals t = t.sz_decimals
let max_leverage t = t.max_leverage
let margin_policy t = t.margin_policy

let equal_margin_policy a b =
  match (a, b) with
  | Cross_and_isolated, Cross_and_isolated | Isolated_only, Isolated_only -> true
  | Cross_and_isolated, Isolated_only | Isolated_only, Cross_and_isolated -> false
;;

let equal a b =
  Coin.equal a.coin b.coin
  && Asset_index.equal a.index b.index
  && Core.Int.equal a.sz_decimals b.sz_decimals
  && Core.Option.equal Leverage.equal a.max_leverage b.max_leverage
  && equal_margin_policy a.margin_policy b.margin_policy
;;

let pp fmt t =
  Stdlib.Format.fprintf
    fmt
    "%a (%a, szDec=%d)"
    Coin.pp
    t.coin
    Asset_index.pp
    t.index
    t.sz_decimals
;;
