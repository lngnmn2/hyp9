type t =
  | Flat
  | Long of Size.t
  | Short of Size.t

let of_decimal d =
  match Decimal.sign d with
  | Decimal.Zero -> Flat
  | Decimal.Positive ->
    (match Size.of_decimal d with
     | Ok sz -> Long sz
     | Error _ -> Flat)
  | Decimal.Negative ->
    (match Size.of_decimal (Decimal.abs d) with
     | Ok sz -> Short sz
     | Error _ -> Flat)
;;

let to_decimal = function
  | Flat -> Decimal.zero
  | Long sz -> Size.to_decimal sz
  | Short sz -> Decimal.neg (Size.to_decimal sz)
;;

let apply_fill ~side sz t =
  let delta =
    match side with
    | Side.Buy -> Size.to_decimal sz
    | Side.Sell -> Decimal.neg (Size.to_decimal sz)
  in
  of_decimal (Decimal.add (to_decimal t) delta)
;;

let compare a b = Decimal.compare (to_decimal a) (to_decimal b)
let equal a b = Decimal.equal (to_decimal a) (to_decimal b)

let pp fmt = function
  | Flat -> Stdlib.Format.pp_print_string fmt "0"
  | Long sz -> Stdlib.Format.fprintf fmt "+%a" Size.pp sz
  | Short sz -> Stdlib.Format.fprintf fmt "-%a" Size.pp sz
;;
