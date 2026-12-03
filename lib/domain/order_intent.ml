type t =
  { coin : Coin.t
  ; side : Side.t
  ; size : Size.t
  ; limit_price : Price.t
  ; order_kind : Order_kind.t
  ; reduce_only : Reduce_only.t
  ; cloid : Cloid.t option
  }

type error =
  | Negative_slippage of { slippage : Decimal.t }
  | Slippage_ge_one_for_sell of { slippage : Decimal.t }
  | Price_error of Price.error

let pp_error fmt = function
  | Negative_slippage { slippage } ->
    Stdlib.Format.fprintf
      fmt
      "Slippage must be non-negative, got %a"
      Decimal.pp
      slippage
  | Slippage_ge_one_for_sell { slippage } ->
    Stdlib.Format.fprintf
      fmt
      "Sell slippage must be < 1.0, got %a"
      Decimal.pp
      slippage
  | Price_error e -> Price.pp_error fmt e
;;

let create ~coin ~side ~size ~limit_price ~order_kind ~reduce_only ~cloid =
  { coin; side; size; limit_price; order_kind; reduce_only; cloid }
;;

let slippage_limit_price ~asset ~side ~slippage ~reference_price =
  match Decimal.sign slippage with
  | Decimal.Negative -> Error (Negative_slippage { slippage })
  | Decimal.Zero | Decimal.Positive ->
    let factor_res =
      match side with
      | Side.Buy -> Ok (Decimal.add Decimal.one slippage)
      | Side.Sell ->
        (match Decimal.compare slippage Decimal.one >= 0 with
         | true -> Error (Slippage_ge_one_for_sell { slippage })
         | false -> Ok (Decimal.sub Decimal.one slippage))
    in
    let open Core.Result.Let_syntax in
    let%bind factor = factor_res in
    let raw_px = Decimal.mul (Price.to_decimal reference_price) factor in
    let%bind pos_px =
      Price.of_decimal raw_px
      |> Core.Result.map_error ~f:(fun e -> Price_error e)
    in
    let is_spot = Asset_index.is_spot (Asset_spec.index asset) in
    let sz_decimals = Asset_spec.sz_decimals asset in
    Price.round_for_market ~is_spot ~sz_decimals pos_px
    |> Core.Result.map_error ~f:(fun e -> Price_error e)
;;

let notional_value t = Size.notional ~price:t.limit_price t.size

let equal a b =
  Coin.equal a.coin b.coin
  && Side.equal a.side b.side
  && Size.equal a.size b.size
  && Price.equal a.limit_price b.limit_price
  && Order_kind.equal a.order_kind b.order_kind
  && Reduce_only.equal a.reduce_only b.reduce_only
  && Core.Option.equal Cloid.equal a.cloid b.cloid
;;

let pp fmt t =
  Stdlib.Format.fprintf
    fmt
    "%a %a %a @ %a (%a, %a)"
    Side.pp
    t.side
    Size.pp
    t.size
    Coin.pp
    t.coin
    Price.pp
    t.limit_price
    Order_kind.pp
    t.order_kind
    Reduce_only.pp
    t.reduce_only
;;
