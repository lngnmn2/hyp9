type t =
  | M1
  | M3
  | M5
  | M15
  | M30
  | H1
  | H2
  | H4
  | H8
  | H12
  | D1
  | D3
  | W1
  | Month1

let to_string = function
  | M1 -> "1m"
  | M3 -> "3m"
  | M5 -> "5m"
  | M15 -> "15m"
  | M30 -> "30m"
  | H1 -> "1h"
  | H2 -> "2h"
  | H4 -> "4h"
  | H8 -> "8h"
  | H12 -> "12h"
  | D1 -> "1d"
  | D3 -> "3d"
  | W1 -> "1w"
  | Month1 -> "1M"
;;

let of_string s =
  match Core.String.strip s with
  | "1m" -> Some M1
  | "3m" -> Some M3
  | "5m" -> Some M5
  | "15m" -> Some M15
  | "30m" -> Some M30
  | "1h" -> Some H1
  | "2h" -> Some H2
  | "4h" -> Some H4
  | "8h" -> Some H8
  | "12h" -> Some H12
  | "1d" -> Some D1
  | "3d" -> Some D3
  | "1w" -> Some W1
  | "1M" -> Some Month1
  | _ -> None
;;

let rank = function
  | M1 -> 0
  | M3 -> 1
  | M5 -> 2
  | M15 -> 3
  | M30 -> 4
  | H1 -> 5
  | H2 -> 6
  | H4 -> 7
  | H8 -> 8
  | H12 -> 9
  | D1 -> 10
  | D3 -> 11
  | W1 -> 12
  | Month1 -> 13
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
