type t = int64

type error =
  | Negative_timestamp of { value : int64 }

let pp_error fmt = function
  | Negative_timestamp { value } ->
    Stdlib.Format.fprintf fmt "Timestamp must be non-negative, got %Ld" value
;;

let of_int64 value =
  match Core.Int64.( >= ) value 0L with
  | true -> Ok value
  | false -> Error (Negative_timestamp { value })
;;

let to_int64 t = t
let add_ms t delta = of_int64 (Int64.add t delta)
let equal = Core.Int64.equal
let compare = Core.Int64.compare
let pp fmt t = Stdlib.Format.fprintf fmt "%Ldms" t
