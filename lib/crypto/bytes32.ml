type t = string

type error =
  | Invalid_byte_length of { expected : int; actual : int }
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }

let zero = Core.String.make 32 '\x00'
let to_raw t = t
let equal = Core.String.equal
let compare = Core.String.compare

let pp_error fmt = function
  | Invalid_byte_length { expected; actual } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid byte length: expected %d, got %d"
      expected
      actual
  | Invalid_hex_length { expected_chars; actual_chars } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid hex length: expected %d chars, got %d"
      expected_chars
      actual_chars
  | Invalid_hex_char { char; index } ->
    Stdlib.Format.fprintf fmt "Invalid hex char %C at index %d" char index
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

let strip_0x s =
  match Core.String.is_prefix s ~prefix:"0x" with
  | true -> Core.String.drop_prefix s 2
  | false ->
    (match Core.String.is_prefix s ~prefix:"0X" with
     | true -> Core.String.drop_prefix s 2
     | false -> s)
;;

let of_raw bytes =
  let len = Core.String.length bytes in
  match Core.Int.equal len 32 with
  | true -> Ok bytes
  | false -> Error (Invalid_byte_length { expected = 32; actual = len })
;;

let of_hex s =
  let body = strip_0x s in
  let len = Core.String.length body in
  match Core.Int.equal len 64 with
  | false -> Error (Invalid_hex_length { expected_chars = 64; actual_chars = len })
  | true ->
    let open Core.Result.Let_syntax in
    let rec decode_bytes idx acc =
      match Core.Int.equal idx 32 with
      | true -> Ok (Core.String.of_char_list (Core.List.rev acc))
      | false ->
        let i0 = idx * 2 in
        let i1 = i0 + 1 in
        let%bind hi = int_of_hex_char i0 body.[i0] in
        let%bind lo = int_of_hex_char i1 body.[i1] in
        let byte_char = Core.Char.of_int_exn ((hi lsl 4) lor lo) in
        decode_bytes (idx + 1) (byte_char :: acc)
    in
    decode_bytes 0 []
;;

let to_hex t =
  Core.String.init 64 ~f:(fun idx ->
    let byte = Core.Char.to_int t.[idx / 2] in
    let nibble =
      match Core.Int.equal (idx mod 2) 0 with
      | true -> (byte lsr 4) land 0xF
      | false -> byte land 0xF
    in
    hex_nibble_of_int nibble)
;;

let to_0x_hex t = "0x" ^ to_hex t

let to_minimal_0x_hex t =
  let full = to_hex t in
  let trimmed = Core.String.lstrip full ~drop:(Core.Char.equal '0') in
  match Core.String.is_empty trimmed with
  | true -> "0x0"
  | false -> "0x" ^ trimmed
;;

let pp fmt t = Stdlib.Format.pp_print_string fmt (to_0x_hex t)
