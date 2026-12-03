type t = Decimal.t

type error =
  | Decimal_error of Decimal.error
  | Negative_amount of { amount : Decimal.t }

let pp_error fmt = function
  | Decimal_error e -> Decimal.pp_error fmt e
  | Negative_amount { amount } ->
    Stdlib.Format.fprintf
      fmt
      "USD amount must be non-negative, got %a"
      Decimal.pp
      amount
;;

let zero = Decimal.zero
let of_decimal d = d

let of_string s =
  Decimal.of_string s |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
;;

let to_decimal t = t
let to_string t = Decimal.to_string t

let to_micro_usd t =
  Decimal.to_scaled_int64 ~scale:6 t
  |> Core.Result.map_error ~f:(fun e -> Decimal_error e)
;;

let add = Decimal.add
let sub = Decimal.sub
let neg = Decimal.neg
let equal = Decimal.equal
let compare = Decimal.compare
let pp fmt t = Stdlib.Format.fprintf fmt "%a USD" Decimal.pp t

module Non_negative = struct
  type t = Decimal.t

  let zero = Decimal.zero

  let of_usd d =
    match Decimal.sign d with
    | Decimal.Negative -> Error (Negative_amount { amount = d })
    | Decimal.Zero | Decimal.Positive -> Ok d
  ;;

  let of_string s =
    let open Core.Result.Let_syntax in
    let%bind u = of_string s in
    of_usd u
  ;;

  let to_usd t = t
  let to_string t = Decimal.to_string t
  let equal = Decimal.equal
  let compare = Decimal.compare
  let pp fmt t = Stdlib.Format.fprintf fmt "%a USD" Decimal.pp t
end
