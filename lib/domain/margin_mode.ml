type t =
  | Cross
  | Isolated

let is_cross = function
  | Cross -> true
  | Isolated -> false
;;

let of_is_cross = function
  | true -> Cross
  | false -> Isolated
;;

let of_string s =
  match Core.String.lowercase (Core.String.strip s) with
  | "cross" -> Some Cross
  | "isolated" -> Some Isolated
  | _ -> None
;;

let to_string = function
  | Cross -> "cross"
  | Isolated -> "isolated"
;;

let rank = function
  | Cross -> 0
  | Isolated -> 1
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
