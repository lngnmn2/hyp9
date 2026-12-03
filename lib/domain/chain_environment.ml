type t =
  | Mainnet
  | Testnet
  | Local

let to_string = function
  | Mainnet -> "mainnet"
  | Testnet -> "testnet"
  | Local -> "local"
;;

let of_string s =
  match Core.String.lowercase (Core.String.strip s) with
  | "mainnet" -> Some Mainnet
  | "testnet" -> Some Testnet
  | "local" -> Some Local
  | _ -> None
;;

let rank = function
  | Mainnet -> 0
  | Testnet -> 1
  | Local -> 2
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
