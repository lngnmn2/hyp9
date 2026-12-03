type t = int

type error =
  | Non_positive_leverage of { value : int }
  | Exceeds_max_leverage of { value : int; max_leverage : int }

type position_leverage =
  | Cross of t
  | Isolated of
      { leverage : t
      ; raw_usd : Usd_amount.t
      }

let pp_error fmt = function
  | Non_positive_leverage { value } ->
    Stdlib.Format.fprintf fmt "Leverage must be >= 1, got %d" value
  | Exceeds_max_leverage { value; max_leverage } ->
    Stdlib.Format.fprintf
      fmt
      "Leverage %dx exceeds max allowed %dx"
      value
      max_leverage
;;

let of_int ?(max_leverage = 200) value =
  match value < 1 with
  | true -> Error (Non_positive_leverage { value })
  | false ->
    (match value > max_leverage with
     | true -> Error (Exceeds_max_leverage { value; max_leverage })
     | false -> Ok value)
;;

let to_int t = t
let equal = Core.Int.equal
let compare = Core.Int.compare
let pp fmt t = Stdlib.Format.fprintf fmt "%dx" t

let equal_position_leverage a b =
  match (a, b) with
  | Cross la, Cross lb -> equal la lb
  | ( Isolated { leverage = la; raw_usd = ra }
    , Isolated { leverage = lb; raw_usd = rb } ) ->
    equal la lb && Usd_amount.equal ra rb
  | Cross _, Isolated _ | Isolated _, Cross _ -> false
;;

let pp_position_leverage fmt = function
  | Cross l -> Stdlib.Format.fprintf fmt "cross %a" pp l
  | Isolated { leverage; raw_usd } ->
    Stdlib.Format.fprintf
      fmt
      "isolated %a (raw %a)"
      pp
      leverage
      Usd_amount.pp
      raw_usd
;;
