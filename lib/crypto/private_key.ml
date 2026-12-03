external raw_seckey_verify : string -> bool = "caml_hl_secp256k1_seckey_verify"

external raw_pubkey_uncompressed
  :  string
  -> string option
  = "caml_hl_secp256k1_pubkey_uncompressed"

external raw_sign_recoverable
  :  string
  -> string
  -> (string * int) option
  = "caml_hl_secp256k1_sign_recoverable"

type t = Bytes32.t

type error =
  | Hex_parse_error of Bytes32.error
  | Invalid_secp256k1_scalar
  | Pubkey_derivation_failed
  | Address_derivation_failed of Address.error
  | Signing_failed

let pp_error fmt = function
  | Hex_parse_error e -> Bytes32.pp_error fmt e
  | Invalid_secp256k1_scalar ->
    Stdlib.Format.pp_print_string
      fmt
      "Secret key is outside valid secp256k1 scalar range [1, n-1]"
  | Pubkey_derivation_failed ->
    Stdlib.Format.pp_print_string fmt "Failed to derive secp256k1 public key"
  | Address_derivation_failed e -> Address.pp_error fmt e
  | Signing_failed ->
    Stdlib.Format.pp_print_string fmt "secp256k1 recoverable signing failed"
;;

let of_bytes32 b =
  match raw_seckey_verify (Bytes32.to_raw b) with
  | true -> Ok b
  | false -> Error Invalid_secp256k1_scalar
;;

let of_hex s =
  let open Core.Result.Let_syntax in
  let%bind b =
    Bytes32.of_hex s |> Core.Result.map_error ~f:(fun e -> Hex_parse_error e)
  in
  of_bytes32 b
;;

let to_address t =
  match raw_pubkey_uncompressed (Bytes32.to_raw t) with
  | None -> Error Pubkey_derivation_failed
  | Some pub65 ->
    Address.of_uncompressed_pubkey pub65
    |> Core.Result.map_error ~f:(fun e -> Address_derivation_failed e)
;;

let sign_compact_recoverable t digest =
  match raw_sign_recoverable (Bytes32.to_raw digest) (Bytes32.to_raw t) with
  | None -> Error Signing_failed
  | Some pair -> Ok pair
;;

let equal a b =
  let sa = Bytes32.to_raw a in
  let sb = Bytes32.to_raw b in
  let rec loop idx acc =
    match Core.Int.equal idx 32 with
    | true -> Core.Int.equal acc 0
    | false ->
      let diff = Core.Char.to_int sa.[idx] lxor Core.Char.to_int sb.[idx] in
      loop (idx + 1) (acc lor diff)
  in
  loop 0 0
;;

let pp fmt t =
  match to_address t with
  | Ok addr -> Stdlib.Format.fprintf fmt "<private-key:%a>" Address.pp addr
  | Error _ -> Stdlib.Format.pp_print_string fmt "<private-key:invalid>"
;;
