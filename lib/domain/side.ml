type t =
  | Buy
  | Sell

let opposite = function
  | Buy -> Sell
  | Sell -> Buy
;;

let is_buy = function
  | Buy -> true
  | Sell -> false
;;

let of_is_buy = function
  | true -> Buy
  | false -> Sell
;;

let of_string s =
  match Core.String.lowercase (Core.String.strip s) with
  | "buy" | "b" | "bid" | "long" -> Some Buy
  | "sell" | "s" | "ask" | "short" -> Some Sell
  | _ -> None
;;

let to_string = function
  | Buy -> "buy"
  | Sell -> "sell"
;;

let rank = function
  | Buy -> 0
  | Sell -> 1
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
