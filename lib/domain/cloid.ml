type t = string

type error =
  | Missing_0x_prefix
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }
  | Negative_cloid_int of { value : int64 }

let pp_error fmt = function
  | Missing_0x_prefix ->
    Stdlib.Format.pp_print_string fmt "Cloid must start with 0x"
  | Invalid_hex_length { expected_chars; actual_chars } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid cloid length: expected %d hex chars, got %d"
      expected_chars
      actual_chars
  | Invalid_hex_char { char; index } ->
    Stdlib.Format.fprintf fmt "Invalid cloid hex char %C at index %d" char index
  | Negative_cloid_int { value } ->
    Stdlib.Format.fprintf fmt "Cloid integer must be non-negative, got %Ld" value
;;

let normalize_hex_char idx = function
  | ('0' .. '9' | 'a' .. 'f') as c -> Ok c
  | 'A' .. 'F' as c -> Ok (Core.Char.lowercase c)
  | c -> Error (Invalid_hex_char { char = c; index = idx })
;;

let of_string s =
  match Core.String.is_prefix s ~prefix:"0x" with
  | false -> Error Missing_0x_prefix
  | true ->
    let body = Core.String.drop_prefix s 2 in
    let len = Core.String.length body in
    (match Core.Int.equal len 32 with
     | false ->
       Error (Invalid_hex_length { expected_chars = 32; actual_chars = len })
     | true ->
       let open Core.Result.Let_syntax in
       let rec check idx acc =
         match Core.Int.equal idx 32 with
         | true -> Ok ("0x" ^ Core.String.of_char_list (Core.List.rev acc))
         | false ->
           let%bind c = normalize_hex_char idx body.[idx] in
           check (idx + 1) (c :: acc)
       in
       check 0 [])
;;

let of_int64 n =
  match Core.Int64.( < ) n 0L with
  | true -> Error (Negative_cloid_int { value = n })
  | false ->
    let hex16 = Stdlib.Printf.sprintf "%016Lx" n in
    Ok ("0x" ^ Core.String.make 16 '0' ^ hex16)
;;

let to_string t = t
let equal = Core.String.equal
let compare = Core.String.compare
let pp fmt t = Stdlib.Format.pp_print_string fmt t
