type t =
  | Gtc
  | Ioc
  | Alo

let of_string s =
  match Core.String.lowercase (Core.String.strip s) with
  | "gtc" -> Some Gtc
  | "ioc" -> Some Ioc
  | "alo" -> Some Alo
  | _ -> None
;;

let to_string = function
  | Gtc -> "Gtc"
  | Ioc -> "Ioc"
  | Alo -> "Alo"
;;

let rank = function
  | Gtc -> 0
  | Ioc -> 1
  | Alo -> 2
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)
let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
