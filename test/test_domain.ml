let unwrap_ok ~msg = function
  | Ok x -> x
  | Error e -> Alcotest.failf "%s: %s" msg e
;;

let coin_exn s =
  Hl_domain.Coin.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Coin.pp_error e)
  |> unwrap_ok ~msg:"coin"
;;

let price_exn s =
  Hl_domain.Price.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Price.pp_error e)
  |> unwrap_ok ~msg:"price"
;;

let size_exn s =
  Hl_domain.Size.of_string s
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Size.pp_error e)
  |> unwrap_ok ~msg:"size"
;;

let lev_exn n =
  Hl_domain.Leverage.of_int n
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Leverage.pp_error e)
  |> unwrap_ok ~msg:"leverage"
;;

let ts_exn n =
  Hl_domain.Timestamp_ms.of_int64 n
  |> Core.Result.map_error ~f:(fun e ->
    Stdlib.Format.asprintf "%a" Hl_domain.Timestamp_ms.pp_error e)
  |> unwrap_ok ~msg:"ts"
;;

let test_decimal_wire_and_scaling () =
  let check_wire raw expected =
    let d =
      Hl_domain.Decimal.of_string raw
      |> Core.Result.map_error ~f:(fun e ->
        Stdlib.Format.asprintf "%a" Hl_domain.Decimal.pp_error e)
      |> unwrap_ok ~msg:"dec"
    in
    let w =
      Hl_domain.Decimal.to_wire_string d
      |> Core.Result.map_error ~f:(fun e ->
        Stdlib.Format.asprintf "%a" Hl_domain.Decimal.pp_error e)
      |> unwrap_ok ~msg:"wire"
    in
    Alcotest.(check string) ("wire " ^ raw) expected w
  in
  check_wire "0.00" "0";
  check_wire "100000.0" "100000";
  check_wire "50000.500" "50000.5";
  check_wire "1e-8" "0.00000001";
  let neg_usd =
    Hl_domain.Decimal.of_string "-10.25"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_domain.Decimal.pp_error e)
    |> unwrap_ok ~msg:"neg_usd"
  in
  let micro =
    Hl_domain.Decimal.to_scaled_int64 ~scale:6 neg_usd
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_domain.Decimal.pp_error e)
    |> unwrap_ok ~msg:"micro"
  in
  Alcotest.(check int64) "micro usd" (-10250000L) micro
;;

let test_price_and_size_invariants () =
  (match Hl_domain.Price.of_string "0" with
   | Error (Hl_domain.Price.Non_positive_price _) -> ()
   | _ -> Alcotest.fail "zero price must be rejected");
  (match Hl_domain.Size.of_string "-1.5" with
   | Error (Hl_domain.Size.Non_positive_size _) -> ()
   | _ -> Alcotest.fail "negative size must be rejected")
;;

let test_order_lifecycle_fsm () =
  let intent =
    Hl_domain.Order_intent.create
      ~coin:(coin_exn "BTC")
      ~side:Hl_domain.Side.Buy
      ~size:(size_exn "1.0")
      ~limit_price:(price_exn "50000")
      ~order_kind:(Hl_domain.Order_kind.Limit Hl_domain.Time_in_force.Gtc)
      ~reduce_only:Hl_domain.Reduce_only.Allow_increase
      ~cloid:None
  in
  let st0 = Hl_domain.Order_lifecycle.draft intent in
  let open Core.Result.Let_syntax in
  let res =
    let%bind st1 =
      Hl_domain.Order_lifecycle.apply_transition
        (Hl_domain.Order_lifecycle.Submit { nonce = ts_exn 1700000000000L })
        st0
    in
    let%bind st2 =
      Hl_domain.Order_lifecycle.apply_transition
        (Hl_domain.Order_lifecycle.Ack_resting { oid = 42L })
        st1
    in
    let%bind st3 =
      Hl_domain.Order_lifecycle.apply_transition
        (Hl_domain.Order_lifecycle.Partial_fill
           { fill_size = size_exn "0.4"; fill_price = price_exn "50000" })
        st2
    in
    let%map st4 =
      Hl_domain.Order_lifecycle.apply_transition
        (Hl_domain.Order_lifecycle.Complete_fill
           { fill_size = size_exn "0.6"; fill_price = price_exn "50000" })
        st3
    in
    Hl_domain.Order_lifecycle.filled_oid st4
  in
  match res with
  | Ok oid -> Alcotest.(check int64) "filled oid" 42L oid
  | Error e ->
    Alcotest.failf "FSM error: %a" Hl_domain.Order_lifecycle.pp_error e
;;

let test_position_apply_fill_and_pnl () =
  let btc = coin_exn "BTC" in
  let p0 = Hl_domain.Position.flat btc in
  let lev = lev_exn 10 in
  let open Core.Result.Let_syntax in
  let res =
    let%bind o1 =
      Hl_domain.Position.apply_fill
        ~fill_coin:btc
        ~side:Hl_domain.Side.Buy
        ~size:(size_exn "2")
        ~price:(price_exn "50000")
        ~default_leverage:lev
        p0
    in
    let%bind o2 =
      Hl_domain.Position.apply_fill
        ~fill_coin:btc
        ~side:Hl_domain.Side.Buy
        ~size:(size_exn "2")
        ~price:(price_exn "52000")
        ~default_leverage:lev
        o1.next_position
    in
    let upnl =
      Hl_domain.Position.unrealized_pnl
        ~mark_price:(price_exn "53000")
        o2.next_position
    in
    Alcotest.(check string)
      "unrealized PnL on 4 BTC long avg 51000 @ 53000"
      "8000"
      (Hl_domain.Usd_amount.to_string upnl);
    let%map o3 =
      Hl_domain.Position.apply_fill
        ~fill_coin:btc
        ~side:Hl_domain.Side.Sell
        ~size:(size_exn "4")
        ~price:(price_exn "53000")
        ~default_leverage:lev
        o2.next_position
    in
    o3
  in
  match res with
  | Ok outcome ->
    Alcotest.(check string)
      "realized PnL"
      "8000"
      (Hl_domain.Usd_amount.to_string outcome.realized_pnl);
    Alcotest.(check bool)
      "returned to flat"
      true
      (Hl_domain.Position.equal outcome.next_position p0)
  | Error e -> Alcotest.failf "Position error: %a" Hl_domain.Position.pp_error e
;;

let dec_gen =
  QCheck.Gen.(
    map2
      (fun coeff scale ->
        let s =
          Stdlib.Printf.sprintf
            "%d.%0*d"
            coeff
            scale
            (abs coeff mod 100)
        in
        match Hl_domain.Decimal.of_string s with
        | Ok d -> d
        | Error _ -> Hl_domain.Decimal.zero)
      (int_range (-10000) 10000)
      (int_range 1 4))
  |> QCheck.make
;;

let prop_decimal_add_comm =
  QCheck.Test.make ~count:200 ~name:"Decimal.add is commutative" QCheck.(pair dec_gen dec_gen) (fun (a, b) ->
    Hl_domain.Decimal.equal
      (Hl_domain.Decimal.add a b)
      (Hl_domain.Decimal.add b a))
;;

let prop_decimal_roundtrip =
  QCheck.Test.make ~count:200 ~name:"Decimal of_string/to_string roundtrip" dec_gen (fun a ->
    match Hl_domain.Decimal.of_string (Hl_domain.Decimal.to_string a) with
    | Ok b -> Hl_domain.Decimal.equal a b
    | Error _ -> false)
;;

let () =
  Alcotest.run
    "hl_domain"
    [ ( "decimal"
      , [ Alcotest.test_case "wire_and_scaling" `Quick test_decimal_wire_and_scaling ] )
    ; ( "invariants"
      , [ Alcotest.test_case "price_size_positive" `Quick test_price_and_size_invariants ] )
    ; ( "fsm"
      , [ Alcotest.test_case "order_lifecycle_fsm" `Quick test_order_lifecycle_fsm ] )
    ; ( "position"
      , [ Alcotest.test_case "apply_fill_and_pnl" `Quick test_position_apply_fill_and_pnl ] )
    ; ( "properties"
      , Core.List.map
          ~f:QCheck_alcotest.to_alcotest
          [ prop_decimal_add_comm; prop_decimal_roundtrip ] )
    ]
;;
