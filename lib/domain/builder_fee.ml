type t =
  { builder : Hl_crypto.Address.t
  ; tenths_of_bps : int
  }

type error =
  | Negative_fee of { tenths_of_bps : int }
  | Excessive_fee of { tenths_of_bps : int }

let pp_error fmt = function
  | Negative_fee { tenths_of_bps } ->
    Stdlib.Format.fprintf
      fmt
      "Builder fee must be non-negative, got %d tenths of bps"
      tenths_of_bps
  | Excessive_fee { tenths_of_bps } ->
    Stdlib.Format.fprintf
      fmt
      "Builder fee %d tenths of bps exceeds 10000"
      tenths_of_bps
;;

let create ~builder ~tenths_of_bps =
  match tenths_of_bps < 0 with
  | true -> Error (Negative_fee { tenths_of_bps })
  | false ->
    (match tenths_of_bps > 10_000 with
     | true -> Error (Excessive_fee { tenths_of_bps })
     | false -> Ok { builder; tenths_of_bps })
;;

let builder t = t.builder
let tenths_of_bps t = t.tenths_of_bps

let equal a b =
  Hl_crypto.Address.equal a.builder b.builder
  && Core.Int.equal a.tenths_of_bps b.tenths_of_bps
;;

let pp fmt t =
  Stdlib.Format.fprintf
    fmt
    "builder(%a, %d tenths-bps)"
    Hl_crypto.Address.pp
    t.builder
    t.tenths_of_bps
;;
