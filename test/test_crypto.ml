let unwrap_ok ~msg = function
  | Ok x -> x
  | Error e -> Alcotest.failf "%s: %s" msg e
;;

let test_keccak_empty () =
  let digest =
    Hl_crypto.Keccak.hash_keccak256 ""
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Keccak.pp_error e)
    |> unwrap_ok ~msg:"keccak empty"
  in
  Alcotest.(check string)
    "empty keccak256"
    "c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
    (Hl_crypto.Bytes32.to_hex digest)
;;

let test_keccak_abc () =
  let digest =
    Hl_crypto.Keccak.hash_keccak256 "abc"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Keccak.pp_error e)
    |> unwrap_ok ~msg:"keccak abc"
  in
  Alcotest.(check string)
    "abc keccak256"
    "4e03657aea45a94fc7d47ba826c8d667c0d1e6e33a64a036ec44f58fa12d6c45"
    (Hl_crypto.Bytes32.to_hex digest)
;;

let test_key_to_address_and_sign_recover () =
  let key =
    Hl_crypto.Private_key.of_hex
      "0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Private_key.pp_error e)
    |> unwrap_ok ~msg:"privkey"
  in
  let addr =
    Hl_crypto.Private_key.to_address key
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Private_key.pp_error e)
    |> unwrap_ok ~msg:"address"
  in
  let checksum =
    Hl_crypto.Address.to_checksum_hex addr
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Address.pp_error e)
    |> unwrap_ok ~msg:"checksum"
  in
  Alcotest.(check string)
    "EIP-55 checksum matches eth_account"
    "0xFCAd0B19bB29D4674531d6f115237E16AfCE377c"
    checksum;
  let digest =
    Hl_crypto.Keccak.hash_keccak256 "hyperliquid"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Keccak.pp_error e)
    |> unwrap_ok ~msg:"digest"
  in
  let sig_ =
    Hl_crypto.Signature.sign key digest
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Signature.pp_error e)
    |> unwrap_ok ~msg:"sign"
  in
  let recovered =
    Hl_crypto.Signature.recover_address ~digest sig_
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Signature.pp_error e)
    |> unwrap_ok ~msg:"recover"
  in
  Alcotest.(check string)
    "recovered address matches key address"
    (Hl_crypto.Address.to_lower_hex addr)
    (Hl_crypto.Address.to_lower_hex recovered)
;;

let test_zero_private_key_rejected () =
  match Hl_crypto.Private_key.of_bytes32 Hl_crypto.Bytes32.zero with
  | Ok _ -> Alcotest.fail "zero key must be rejected"
  | Error Hl_crypto.Private_key.Invalid_secp256k1_scalar -> ()
  | Error e ->
    Alcotest.failf "unexpected error: %a" Hl_crypto.Private_key.pp_error e
;;

let test_private_key_pp_redacts () =
  let key =
    Hl_crypto.Private_key.of_hex
      "0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Private_key.pp_error e)
    |> unwrap_ok ~msg:"privkey"
  in
  let rendered = Stdlib.Format.asprintf "%a" Hl_crypto.Private_key.pp key in
  Alcotest.(check bool)
    "redacts secret scalar"
    false
    (Core.String.is_substring rendered ~substring:"0123456789abcdef")
;;

let test_utf8_validation_and_nfkd () =
  (match Hl_crypto.Utf8_text.of_string "\xff\xfe" with
   | Error (Hl_crypto.Utf8_text.Invalid_utf8 _) -> ()
   | _ -> Alcotest.fail "invalid utf8 must fail");
  (match Hl_crypto.Utf8_text.of_string "BTC\x00" with
   | Error (Hl_crypto.Utf8_text.Forbidden_control_char _) -> ()
   | _ -> Alcotest.fail "control char must fail");
  let txt =
    Hl_crypto.Utf8_text.of_string "ﬁ"
    |> Core.Result.map_error ~f:(fun e ->
      Stdlib.Format.asprintf "%a" Hl_crypto.Utf8_text.pp_error e)
    |> unwrap_ok ~msg:"ligature"
  in
  let nfkd = Hl_crypto.Utf8_text.normalize Hl_crypto.Utf8_text.Nfkd txt in
  Alcotest.(check string) "NFKD decomposes ligature" "fi" (Hl_crypto.Utf8_text.to_string nfkd)
;;

let bytes32_gen =
  QCheck.Gen.(map (fun cs -> Core.String.of_char_list cs) (list_size (return 32) char))
  |> QCheck.make
;;

let prop_bytes32_roundtrip =
  QCheck.Test.make ~count:200 ~name:"Bytes32 raw/hex roundtrip" bytes32_gen (fun raw ->
    match Hl_crypto.Bytes32.of_raw raw with
    | Error _ -> false
    | Ok b ->
      let hex = Hl_crypto.Bytes32.to_0x_hex b in
      (match Hl_crypto.Bytes32.of_hex hex with
       | Error _ -> false
       | Ok b2 -> Hl_crypto.Bytes32.equal b b2))
;;

let prop_sign_recover_law =
  QCheck.Test.make
    ~count:50
    ~name:"Signature recover(sign(k, d), d) = address(k)"
    bytes32_gen
    (fun raw_digest ->
      let key_res =
        Hl_crypto.Private_key.of_hex
          "0x0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
      in
      match (key_res, Hl_crypto.Bytes32.of_raw raw_digest) with
      | Ok key, Ok digest ->
        (match
           ( Hl_crypto.Private_key.to_address key
           , Hl_crypto.Signature.sign key digest )
         with
         | Ok expected_addr, Ok sig_ ->
           (match Hl_crypto.Signature.recover_address ~digest sig_ with
            | Ok rec_addr -> Hl_crypto.Address.equal expected_addr rec_addr
            | Error _ -> false)
         | _ -> false)
      | _ -> false)
;;

let prop_utf8_nfkd_idempotent =
  QCheck.Test.make
    ~count:100
    ~name:"Utf8_text.normalize Nfkd is idempotent"
    QCheck.string_printable
    (fun s ->
      match Hl_crypto.Utf8_text.of_string s with
      | Error _ -> true
      | Ok t ->
        let n1 = Hl_crypto.Utf8_text.normalize Hl_crypto.Utf8_text.Nfkd t in
        let n2 = Hl_crypto.Utf8_text.normalize Hl_crypto.Utf8_text.Nfkd n1 in
        Hl_crypto.Utf8_text.equal n1 n2)
;;

let () =
  Alcotest.run
    "hl_crypto"
    [ ( "keccak"
      , [ Alcotest.test_case "empty" `Quick test_keccak_empty
        ; Alcotest.test_case "abc" `Quick test_keccak_abc
        ] )
    ; ( "secp256k1"
      , [ Alcotest.test_case "key_to_address_and_sign_recover" `Quick test_key_to_address_and_sign_recover
        ; Alcotest.test_case "zero_key_rejected" `Quick test_zero_private_key_rejected
        ; Alcotest.test_case "pp_redacts_secret" `Quick test_private_key_pp_redacts
        ] )
    ; ( "utf8"
      , [ Alcotest.test_case "validation_and_nfkd" `Quick test_utf8_validation_and_nfkd ] )
    ; ( "properties"
      , Core.List.map
          ~f:QCheck_alcotest.to_alcotest
          [ prop_bytes32_roundtrip; prop_sign_recover_law; prop_utf8_nfkd_idempotent ] )
    ]
;;
