type t =
  | Reduce_only
  | Allow_increase

let to_bool = function
  | Reduce_only -> true
  | Allow_increase -> false
;;

let of_bool = function
  | true -> Reduce_only
  | false -> Allow_increase
;;

let rank = function
  | Allow_increase -> 0
  | Reduce_only -> 1
;;

let compare a b = Core.Int.compare (rank a) (rank b)
let equal a b = Core.Int.equal (rank a) (rank b)

let pp fmt = function
  | Reduce_only -> Stdlib.Format.pp_print_string fmt "reduce_only"
  | Allow_increase -> Stdlib.Format.pp_print_string fmt "allow_increase"
;;
