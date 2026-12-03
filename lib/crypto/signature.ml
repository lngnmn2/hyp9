external raw_recover_uncompressed
  :  string
  -> string
  -> int
  -> string option
  = "caml_hl_secp256k1_recover_uncompressed"

module Recovery_id = struct
  type t =
    | Rec_0
    | Rec_1
    | Rec_2
    | Rec_3

  let of_recid = function
    | 0 -> Some Rec_0
    | 1 -> Some Rec_1
    | 2 -> Some Rec_2
    | 3 -> Some Rec_3
    | _ -> None
  ;;

  let of_v = function
    | 27 -> Some Rec_0
    | 28 -> Some Rec_1
    | 29 -> Some Rec_2
    | 30 -> Some Rec_3
    | _ -> None
  ;;

  let to_recid = function
    | Rec_0 -> 0
    | Rec_1 -> 1
    | Rec_2 -> 2
    | Rec_3 -> 3
  ;;

  let to_v t = 27 + to_recid t
  let compare a b = Core.Int.compare (to_recid a) (to_recid b)
  let equal a b = Core.Int.equal (to_recid a) (to_recid b)
  let pp fmt t = Stdlib.Format.fprintf fmt "v=%d" (to_v t)
end

type t =
  { r : Bytes32.t
  ; s : Bytes32.t
  ; recovery_id : Recovery_id.t
  }

type error =
  | Private_key_error of Private_key.error
  | Invalid_compact_length of { actual : int }
  | Invalid_recovery_id of { recid : int }
  | Invalid_v_value of { v : int }
  | Invalid_r_or_s of Bytes32.error
  | Recovery_failed
  | Address_error of Address.error

let pp_error fmt = function
  | Private_key_error e -> Private_key.pp_error fmt e
  | Invalid_compact_length { actual } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid compact signature length: expected 64, got %d"
      actual
  | Invalid_recovery_id { recid } ->
    Stdlib.Format.fprintf fmt "Invalid secp256k1 recovery id: %d" recid
  | Invalid_v_value { v } ->
    Stdlib.Format.fprintf fmt "Invalid Ethereum signature v value: %d" v
  | Invalid_r_or_s e -> Bytes32.pp_error fmt e
  | Recovery_failed ->
    Stdlib.Format.pp_print_string fmt "ECDSA public key recovery failed"
  | Address_error e -> Address.pp_error fmt e
;;

let of_r_s_recid ~r ~s ~recovery_id = { r; s; recovery_id }

let of_r_s_v ~r ~s ~v =
  match Recovery_id.of_v v with
  | Some recovery_id -> Ok { r; s; recovery_id }
  | None -> Error (Invalid_v_value { v })
;;

let sign key digest =
  let open Core.Result.Let_syntax in
  let%bind compact, recid =
    Private_key.sign_compact_recoverable key digest
    |> Core.Result.map_error ~f:(fun e -> Private_key_error e)
  in
  let len = Core.String.length compact in
  let%bind () =
    match Core.Int.equal len 64 with
    | true -> Ok ()
    | false -> Error (Invalid_compact_length { actual = len })
  in
  let%bind r =
    Bytes32.of_raw (Core.String.sub compact ~pos:0 ~len:32)
    |> Core.Result.map_error ~f:(fun e -> Invalid_r_or_s e)
  in
  let%bind s =
    Bytes32.of_raw (Core.String.sub compact ~pos:32 ~len:32)
    |> Core.Result.map_error ~f:(fun e -> Invalid_r_or_s e)
  in
  let%map recovery_id =
    Recovery_id.of_recid recid
    |> Core.Result.of_option ~error:(Invalid_recovery_id { recid })
  in
  { r; s; recovery_id }
;;

let recover_address ~digest t =
  let compact = Bytes32.to_raw t.r ^ Bytes32.to_raw t.s in
  let recid = Recovery_id.to_recid t.recovery_id in
  match raw_recover_uncompressed (Bytes32.to_raw digest) compact recid with
  | None -> Error Recovery_failed
  | Some pub65 ->
    Address.of_uncompressed_pubkey pub65
    |> Core.Result.map_error ~f:(fun e -> Address_error e)
;;

let r t = t.r
let s t = t.s
let recovery_id t = t.recovery_id
let v_int t = Recovery_id.to_v t.recovery_id
let r_minimal_0x_hex t = Bytes32.to_minimal_0x_hex t.r
let s_minimal_0x_hex t = Bytes32.to_minimal_0x_hex t.s
let r_0x_hex t = Bytes32.to_0x_hex t.r
let s_0x_hex t = Bytes32.to_0x_hex t.s

let compare a b =
  match Bytes32.compare a.r b.r with
  | 0 ->
    (match Bytes32.compare a.s b.s with
     | 0 -> Recovery_id.compare a.recovery_id b.recovery_id
     | c -> c)
  | c -> c
;;

let equal a b = Core.Int.equal (compare a b) 0

let pp fmt t =
  Stdlib.Format.fprintf
    fmt
    "{r=%s; s=%s; v=%d}"
    (r_minimal_0x_hex t)
    (s_minimal_0x_hex t)
    (v_int t)
;;
