type field_type =
  | T_string
  | T_bytes32
  | T_address
  | T_uint256
  | T_uint64
  | T_bool

type field_value =
  | V_string of string
  | V_bytes32 of Hl_crypto.Bytes32.t
  | V_address of Hl_crypto.Address.t
  | V_uint256 of Z.t
  | V_uint64 of int64
  | V_bool of bool

type typed_field =
  { name : string
  ; field_type : field_type
  ; value : field_value
  }

type domain =
  { name : string
  ; version : string
  ; chain_id : Z.t
  ; verifying_contract : Hl_crypto.Address.t
  }

type error =
  | Field_type_mismatch of { field_name : string }
  | Negative_unsigned_int of { field_name : string }
  | Keccak_error of Hl_crypto.Keccak.error

let pp_error fmt = function
  | Field_type_mismatch { field_name } ->
    Stdlib.Format.fprintf fmt "EIP-712 type mismatch on field %S" field_name
  | Negative_unsigned_int { field_name } ->
    Stdlib.Format.fprintf
      fmt
      "EIP-712 unsigned integer field %S cannot be negative"
      field_name
  | Keccak_error e -> Hl_crypto.Keccak.pp_error fmt e
;;

let keccak s =
  Hl_crypto.Keccak.hash_keccak256 s
  |> Core.Result.map_error ~f:(fun e -> Keccak_error e)
;;

let solidity_type_name = function
  | T_string -> "string"
  | T_bytes32 -> "bytes32"
  | T_address -> "address"
  | T_uint256 -> "uint256"
  | T_uint64 -> "uint64"
  | T_bool -> "bool"
;;

let encode_type ~primary_type fields =
  let params =
    Core.List.map fields ~f:(fun f ->
      solidity_type_name f.field_type ^ " " ^ f.name)
    |> Core.String.concat ~sep:","
  in
  primary_type ^ "(" ^ params ^ ")"
;;

let pad_uint256_be ~field_name z =
  match Z.lt z Z.zero with
  | true -> Error (Negative_unsigned_int { field_name })
  | false ->
    let rec extract idx acc rem =
      match Core.Int.equal idx 32 with
      | true -> Ok (Core.String.of_char_list acc)
      | false ->
        let byte = Z.to_int (Z.logand rem (Z.of_int 0xFF)) in
        let c = Core.Char.of_int_exn byte in
        extract (idx + 1) (c :: acc) (Z.shift_right rem 8)
    in
    extract 0 [] z
;;

let encode_field f =
  let open Core.Result.Let_syntax in
  match (f.field_type, f.value) with
  | T_string, V_string s ->
    let%map h = keccak s in
    Hl_crypto.Bytes32.to_raw h
  | T_bytes32, V_bytes32 b -> Ok (Hl_crypto.Bytes32.to_raw b)
  | T_address, V_address addr ->
    Ok (Core.String.make 12 '\x00' ^ Hl_crypto.Address.to_raw addr)
  | T_uint256, V_uint256 z -> pad_uint256_be ~field_name:f.name z
  | T_uint64, V_uint64 n ->
    (match Core.Int64.( < ) n 0L with
     | true -> Error (Negative_unsigned_int { field_name = f.name })
     | false -> pad_uint256_be ~field_name:f.name (Z.of_int64 n))
  | T_bool, V_bool b ->
    let last_byte =
      match b with
      | true -> '\x01'
      | false -> '\x00'
    in
    Ok (Core.String.make 31 '\x00' ^ Core.String.of_char last_byte)
  | T_string, _
  | T_bytes32, _
  | T_address, _
  | T_uint256, _
  | T_uint64, _
  | T_bool, _ -> Error (Field_type_mismatch { field_name = f.name })
;;

let hash_struct ~primary_type ~fields =
  let open Core.Result.Let_syntax in
  let type_str = encode_type ~primary_type fields in
  let%bind type_hash = keccak type_str in
  let%bind encoded_values =
    Core.List.map fields ~f:encode_field |> Core.Result.all
  in
  let payload =
    Hl_crypto.Bytes32.to_raw type_hash ^ Core.String.concat encoded_values
  in
  keccak payload
;;

let domain_fields d =
  [ { name = "name"; field_type = T_string; value = V_string d.name }
  ; { name = "version"; field_type = T_string; value = V_string d.version }
  ; { name = "chainId"; field_type = T_uint256; value = V_uint256 d.chain_id }
  ; { name = "verifyingContract"
    ; field_type = T_address
    ; value = V_address d.verifying_contract
    }
  ]
;;

let signing_digest ~domain ~primary_type ~fields =
  let open Core.Result.Let_syntax in
  let%bind dom_sep =
    hash_struct ~primary_type:"EIP712Domain" ~fields:(domain_fields domain)
  in
  let%bind struct_hash = hash_struct ~primary_type ~fields in
  let preimage =
    "\x19\x01"
    ^ Hl_crypto.Bytes32.to_raw dom_sep
    ^ Hl_crypto.Bytes32.to_raw struct_hash
  in
  keccak preimage
;;
