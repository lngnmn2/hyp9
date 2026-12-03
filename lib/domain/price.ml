type t = Decimal.t

type error =
  | Non_positive_price of { decimal : Decimal.t }
  | Decimal_error of Decimal.error

let pp_error fmt = function
  | Non_positive_price { decimal } ->
    Stdlib.Format.fprintf
      fmt
      "Price must be strictly positive, got %a"
      Decimal.pp
      decimal
  | Decimal_error e -> Decimal.pp_error fmt e
;;

let of_decimal d =
  match Decimal.sign d with
  | Decimal.Positive -> Ok d
  | Decimal.Zero | Decimal.Negative -> Error (Non_positive_price { decimal = d })
;;

let of_string s =
  let open Core.Result.Let_syntax in
  let%bind d =
    Decimal.of_string s |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
  in
  of_decimal d
;;

let to_decimal t = t
let to_string t = Decimal.to_string t

let round_for_market ~is_spot ~sz_decimals t =
  let max_decimals =
    match is_spot with
    | true -> 8 - sz_decimals
    | false -> 6 - sz_decimals
  in
  let clamped_decimals = Core.Int.max 0 max_decimals in
  let open Core.Result.Let_syntax in
  let%bind sig5 =
    Decimal.round_sig_figs ~sig_figs:5 t
    |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
  in
  let%bind dec =
    Decimal.round_decimals ~decimals:clamped_decimals sig5
    |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
  in
  of_decimal dec
;;

let equal = Decimal.equal
let compare = Decimal.compare
let pp = Decimal.pp
