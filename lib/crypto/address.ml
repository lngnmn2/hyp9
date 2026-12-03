type t = string

type error =
  | Invalid_byte_length of { expected : int; actual : int }
  | Missing_0x_prefix
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }
  | Invalid_uncompressed_pubkey
  | Checksum_hash_failure of Keccak.error

let zero = Core.String.make 20 '\x00'
let to_raw t = t
let equal = Core.String.equal
let compare = Core.String.compare

let pp_error fmt = function
  | Invalid_byte_length { expected; actual } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid address byte length: expected %d, got %d"
      expected
      actual
  | Missing_0x_prefix ->
    Stdlib.Format.pp_print_string fmt "Address hex must start with 0x"
  | Invalid_hex_length { expected_chars; actual_chars } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid address hex length: expected %d chars, got %d"
      expected_chars
      actual_chars
  | Invalid_hex_char { char; index } ->
    Stdlib.Format.fprintf fmt "Invalid address hex char %C at index %d" char index
  | Invalid_uncompressed_pubkey ->
    Stdlib.Format.pp_print_string fmt "Invalid 65-byte uncompressed public key"
  | Checksum_hash_failure e -> Keccak.pp_error fmt e
;;

let hex_nibble_of_int n =
  match n < 10 with
  | true -> Core.Char.of_int_exn (Core.Char.to_int '0' + n)
  | false -> Core.Char.of_int_exn (Core.Char.to_int 'a' + (n - 10))
;;

let int_of_hex_char idx c =
  match c with
  | '0' .. '9' -> Ok (Core.Char.to_int c - Core.Char.to_int '0')
  | 'a' .. 'f' -> Ok (Core.Char.to_int c - Core.Char.to_int 'a' + 10)
  | 'A' .. 'F' -> Ok (Core.Char.to_int c - Core.Char.to_int 'A' + 10)
  | _ -> Error (Invalid_hex_char { char = c; index = idx })
;;

let of_raw bytes =
  let len = Core.String.length bytes in
  match Core.Int.equal len 20 with
  | true -> Ok bytes
  | false -> Error (Invalid_byte_length { expected = 20; actual = len })
;;

let of_hex s =
  match Core.String.is_prefix s ~prefix:"0x" || Core.String.is_prefix s ~prefix:"0X" with
  | false -> Error Missing_0x_prefix
  | true ->
    let body = Core.String.drop_prefix s 2 in
    let len = Core.String.length body in
    (match Core.Int.equal len 40 with
     | false ->
       Error (Invalid_hex_length { expected_chars = 40; actual_chars = len })
     | true ->
       let open Core.Result.Let_syntax in
       let rec decode_bytes idx acc =
         match Core.Int.equal idx 20 with
         | true -> Ok (Core.String.of_char_list (Core.List.rev acc))
         | false ->
           let i0 = idx * 2 in
           let i1 = i0 + 1 in
           let%bind hi = int_of_hex_char i0 body.[i0] in
           let%bind lo = int_of_hex_char i1 body.[i1] in
           let byte_char = Core.Char.of_int_exn ((hi lsl 4) lor lo) in
           decode_bytes (idx + 1) (byte_char :: acc)
       in
       decode_bytes 0 [])
;;

let of_uncompressed_pubkey pub65 =
  match
    Core.Int.equal (Core.String.length pub65) 65
    && Core.Char.equal pub65.[0] '\x04'
  with
  | false -> Error Invalid_uncompressed_pubkey
  | true ->
    let body64 = Core.String.sub pub65 ~pos:1 ~len:64 in
    let open Core.Result.Let_syntax in
    let%bind digest =
      Keccak.hash_keccak256 body64
      |> Core.Result.map_error ~f:(fun e -> Checksum_hash_failure e)
    in
    let raw20 = Core.String.sub (Bytes32.to_raw digest) ~pos:12 ~len:20 in
    of_raw raw20
;;

let to_hex_body t =
  Core.String.init 40 ~f:(fun idx ->
    let byte = Core.Char.to_int t.[idx / 2] in
    let nibble =
      match Core.Int.equal (idx mod 2) 0 with
      | true -> (byte lsr 4) land 0xF
      | false -> byte land 0xF
    in
    hex_nibble_of_int nibble)
;;

let to_lower_hex t = "0x" ^ to_hex_body t

let to_checksum_hex t =
  let body = to_hex_body t in
  let open Core.Result.Let_syntax in
  let%map hash =
    Keccak.hash_keccak256 body
    |> Core.Result.map_error ~f:(fun e -> Checksum_hash_failure e)
  in
  let hash_raw = Bytes32.to_raw hash in
  let checksum_body =
    Core.String.init 40 ~f:(fun idx ->
      let c = body.[idx] in
      match c with
      | 'a' .. 'f' ->
        let hbyte = Core.Char.to_int hash_raw.[idx / 2] in
        let hnibble =
          match Core.Int.equal (idx mod 2) 0 with
          | true -> (hbyte lsr 4) land 0xF
          | false -> hbyte land 0xF
        in
        (match hnibble >= 8 with
         | true -> Core.Char.uppercase c
         | false -> c)
      | _ -> c)
  in
  "0x" ^ checksum_body
;;

let pp fmt t = Stdlib.Format.pp_print_string fmt (to_lower_hex t)
