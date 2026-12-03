type open_position =
  { coin : Coin.t
  ; side : Side.t
  ; size : Size.t
  ; entry_price : Price.t
  ; leverage : Leverage.position_leverage
  ; margin_used : Usd_amount.Non_negative.t
  ; liquidation_price : Price.t option
  }

type t =
  | Flat of Coin.t
  | Open of open_position

type fill_outcome =
  { next_position : t
  ; realized_pnl : Usd_amount.t
  }

type error =
  | Coin_mismatch of { position_coin : Coin.t; fill_coin : Coin.t }
  | Decimal_error of Decimal.error

let pp_error fmt = function
  | Coin_mismatch { position_coin; fill_coin } ->
    Stdlib.Format.fprintf
      fmt
      "Fill coin %a does not match position coin %a"
      Coin.pp
      fill_coin
      Coin.pp
      position_coin
  | Decimal_error e -> Decimal.pp_error fmt e
;;

let flat coin = Flat coin

let coin = function
  | Flat c -> c
  | Open p -> p.coin
;;

let signed_size = function
  | Flat _ -> Signed_size.Flat
  | Open p ->
    (match p.side with
     | Side.Buy -> Signed_size.Long p.size
     | Side.Sell -> Signed_size.Short p.size)
;;

let notional_value ~mark_price = function
  | Flat _ -> Usd_amount.Non_negative.zero
  | Open p ->
    let raw = Size.notional ~price:mark_price p.size in
    (match Usd_amount.Non_negative.of_usd (Usd_amount.of_decimal raw) with
     | Ok u -> u
     | Error _ -> Usd_amount.Non_negative.zero)
;;

let initial_margin_required ~mark_price ~leverage t =
  let ntl = Usd_amount.to_decimal (Usd_amount.Non_negative.to_usd (notional_value ~mark_price t)) in
  let lev = Decimal.of_int (Leverage.to_int leverage) in
  let open Core.Result.Let_syntax in
  let%map q =
    Decimal.div_round ~scale:6 ntl lev
    |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
  in
  match Usd_amount.Non_negative.of_usd (Usd_amount.of_decimal q) with
  | Ok u -> u
  | Error _ -> Usd_amount.Non_negative.zero
;;

let unrealized_pnl ~mark_price = function
  | Flat _ -> Usd_amount.zero
  | Open p ->
    let diff = Decimal.sub (Price.to_decimal mark_price) (Price.to_decimal p.entry_price) in
    let szi =
      match p.side with
      | Side.Buy -> Size.to_decimal p.size
      | Side.Sell -> Decimal.neg (Size.to_decimal p.size)
    in
    Usd_amount.of_decimal (Decimal.mul szi diff)
;;

let roe ~mark_price = function
  | Flat _ -> Ok Decimal.zero
  | Open p ->
    let margin = Usd_amount.to_decimal (Usd_amount.Non_negative.to_usd p.margin_used) in
    (match Decimal.sign margin with
     | Decimal.Zero | Decimal.Negative -> Ok Decimal.zero
     | Decimal.Positive ->
       let upnl = Usd_amount.to_decimal (unrealized_pnl ~mark_price (Open p)) in
       Decimal.div_round ~scale:8 upnl margin
       |> Core.Result.map_error ~f:(fun e -> Decimal_error e))
;;

let leverage_ratio = function
  | Leverage.Cross l -> l
  | Leverage.Isolated { leverage; _ } -> leverage
;;

let estimated_liquidation_price ~maintenance_margin_fraction = function
  | Flat _ -> None
  | Open p ->
    let lev = Decimal.of_int (Leverage.to_int (leverage_ratio p.leverage)) in
    (match Decimal.div_round ~scale:8 Decimal.one lev with
     | Error _ -> None
     | Ok inv_lev ->
       let entry = Price.to_decimal p.entry_price in
       let adj = Decimal.sub inv_lev maintenance_margin_fraction in
       let raw_liq =
         match p.side with
         | Side.Buy -> Decimal.mul entry (Decimal.sub Decimal.one adj)
         | Side.Sell -> Decimal.mul entry (Decimal.add Decimal.one adj)
       in
       (match Price.of_decimal raw_liq with
        | Ok px -> Some px
        | Error _ -> None))
;;

let compute_margin ~size ~price ~leverage_int =
  let ntl = Size.notional ~price size in
  let lev = Decimal.of_int leverage_int in
  match Decimal.div_round ~scale:6 ntl lev with
  | Error _ -> Usd_amount.Non_negative.zero
  | Ok m ->
    (match Usd_amount.Non_negative.of_usd (Usd_amount.of_decimal m) with
     | Ok u -> u
     | Error _ -> Usd_amount.Non_negative.zero)
;;

let realized_pnl_for_close ~pos_side ~entry_price ~exit_price ~closed_size =
  let diff =
    match pos_side with
    | Side.Buy -> Decimal.sub (Price.to_decimal exit_price) (Price.to_decimal entry_price)
    | Side.Sell -> Decimal.sub (Price.to_decimal entry_price) (Price.to_decimal exit_price)
  in
  Usd_amount.of_decimal (Decimal.mul (Size.to_decimal closed_size) diff)
;;

let apply_fill ~fill_coin ~side ~size ~price ~default_leverage t =
  match Coin.equal (coin t) fill_coin with
  | false -> Error (Coin_mismatch { position_coin = coin t; fill_coin })
  | true ->
    (match t with
     | Flat c ->
       let lev_int = Leverage.to_int default_leverage in
       let margin_used = compute_margin ~size ~price ~leverage_int:lev_int in
       Ok
         { next_position =
             Open
               { coin = c
               ; side
               ; size
               ; entry_price = price
               ; leverage = Leverage.Cross default_leverage
               ; margin_used
               ; liquidation_price = None
               }
         ; realized_pnl = Usd_amount.zero
         }
     | Open p ->
       let lev_ratio = leverage_ratio p.leverage in
       let lev_int = Leverage.to_int lev_ratio in
       (match Side.equal p.side side with
        | true ->
          let total_sz = Size.add p.size size in
          let prev_ntl = Size.notional ~price:p.entry_price p.size in
          let fill_ntl = Size.notional ~price size in
          let open Core.Result.Let_syntax in
          let%bind avg_dec =
            Decimal.div_round
              ~scale:8
              (Decimal.add prev_ntl fill_ntl)
              (Size.to_decimal total_sz)
            |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
          in
          let avg_entry =
            match Price.of_decimal avg_dec with
            | Ok px -> px
            | Error _ -> price
          in
          let margin_used = compute_margin ~size:total_sz ~price:avg_entry ~leverage_int:lev_int in
          Ok
            { next_position =
                Open
                  { p with
                    size = total_sz
                  ; entry_price = avg_entry
                  ; margin_used
                  }
            ; realized_pnl = Usd_amount.zero
            }
        | false ->
          (match Size.compare size p.size with
           | 0 ->
             let pnl =
               realized_pnl_for_close
                 ~pos_side:p.side
                 ~entry_price:p.entry_price
                 ~exit_price:price
                 ~closed_size:p.size
             in
             Ok { next_position = Flat p.coin; realized_pnl = pnl }
           | c when c < 0 ->
             let pnl =
               realized_pnl_for_close
                 ~pos_side:p.side
                 ~entry_price:p.entry_price
                 ~exit_price:price
                 ~closed_size:size
             in
             let rem_sz =
               match Size.sub p.size size with
               | Ok s -> s
               | Error _ -> p.size
             in
             let margin_used =
               compute_margin ~size:rem_sz ~price:p.entry_price ~leverage_int:lev_int
             in
             Ok
               { next_position = Open { p with size = rem_sz; margin_used }
               ; realized_pnl = pnl
               }
           | _ ->
             let pnl =
               realized_pnl_for_close
                 ~pos_side:p.side
                 ~entry_price:p.entry_price
                 ~exit_price:price
                 ~closed_size:p.size
             in
             let flipped_sz =
               match Size.sub size p.size with
               | Ok s -> s
               | Error _ -> size
             in
             let margin_used =
               compute_margin ~size:flipped_sz ~price ~leverage_int:lev_int
             in
             Ok
               { next_position =
                   Open
                     { p with
                       side
                     ; size = flipped_sz
                     ; entry_price = price
                     ; margin_used
                     }
               ; realized_pnl = pnl
               })))
;;

let equal a b =
  match (a, b) with
  | Flat ca, Flat cb -> Coin.equal ca cb
  | Open pa, Open pb ->
    Coin.equal pa.coin pb.coin
    && Side.equal pa.side pb.side
    && Size.equal pa.size pb.size
    && Price.equal pa.entry_price pb.entry_price
    && Leverage.equal_position_leverage pa.leverage pb.leverage
    && Usd_amount.Non_negative.equal pa.margin_used pb.margin_used
    && Core.Option.equal Price.equal pa.liquidation_price pb.liquidation_price
  | Flat _, Open _ | Open _, Flat _ -> false
;;

let pp fmt = function
  | Flat c -> Stdlib.Format.fprintf fmt "%a: Flat" Coin.pp c
  | Open p ->
    Stdlib.Format.fprintf
      fmt
      "%a: %a %a @ %a (%a, margin %a)"
      Coin.pp
      p.coin
      Side.pp
      p.side
      Size.pp
      p.size
      Price.pp
      p.entry_price
      Leverage.pp_position_leverage
      p.leverage
      Usd_amount.Non_negative.pp
      p.margin_used
;;
