type t = string

type error =
  | Empty_coin
  | Invalid_utf8 of Hl_crypto.Utf8_text.error
  | Surrounding_whitespace

let pp_error fmt = function
  | Empty_coin -> Stdlib.Format.pp_print_string fmt "Coin symbol cannot be empty"
  | Invalid_utf8 e -> Hl_crypto.Utf8_text.pp_error fmt e
  | Surrounding_whitespace ->
    Stdlib.Format.pp_print_string
      fmt
      "Coin symbol cannot have leading or trailing whitespace"
;;

let of_string raw =
  let open Core.Result.Let_syntax in
  let%bind utf8 =
    Hl_crypto.Utf8_text.of_string raw
    |> Core.Result.map_error ~f:(fun e -> Invalid_utf8 e)
  in
  let s = Hl_crypto.Utf8_text.to_string utf8 in
  match Core.String.is_empty s with
  | true -> Error Empty_coin
  | false ->
    (match Core.String.equal s (Core.String.strip s) with
     | true -> Ok s
     | false -> Error Surrounding_whitespace)
;;

let to_string t = t

let dex_prefix t =
  match Core.String.lsplit2 t ~on:':' with
  | Some (dex, _) ->
    (match Core.String.is_empty dex with
     | true -> None
     | false -> Some dex)
  | None -> None
;;

let equal = Core.String.equal
let compare = Core.String.compare
let pp fmt t = Stdlib.Format.pp_print_string fmt t
