type t = Decimal.t

type error =
  | Non_positive_size of { decimal : Decimal.t }
  | Decimal_error of Decimal.error

let pp_error fmt = function
  | Non_positive_size { decimal } ->
    Stdlib.Format.fprintf
      fmt
      "Size must be strictly positive, got %a"
      Decimal.pp
      decimal
  | Decimal_error e -> Decimal.pp_error fmt e
;;

let of_decimal d =
  match Decimal.sign d with
  | Decimal.Positive -> Ok d
  | Decimal.Zero | Decimal.Negative -> Error (Non_positive_size { decimal = d })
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
let add = Decimal.add
let sub a b = of_decimal (Decimal.sub a b)
let notional ~price t = Decimal.mul (Price.to_decimal price) t
let equal = Decimal.equal
let compare = Decimal.compare
let pp = Decimal.pp
