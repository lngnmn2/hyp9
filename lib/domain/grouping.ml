type t =
  | Na
  | Normal_tpsl
  | Position_tpsl
  | Priority of int

let rank = function
  | Na -> 0
  | Normal_tpsl -> 1
  | Position_tpsl -> 2
  | Priority _ -> 3
;;

let compare a b =
  match (a, b) with
  | Priority pa, Priority pb -> Core.Int.compare pa pb
  | _ -> Core.Int.compare (rank a) (rank b)
;;

let equal a b = Core.Int.equal (compare a b) 0

let pp fmt = function
  | Na -> Stdlib.Format.pp_print_string fmt "na"
  | Normal_tpsl -> Stdlib.Format.pp_print_string fmt "normalTpsl"
  | Position_tpsl -> Stdlib.Format.pp_print_string fmt "positionTpsl"
  | Priority p -> Stdlib.Format.fprintf fmt "priority(%d)" p
;;
