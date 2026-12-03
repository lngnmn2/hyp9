external raw_keccak256 : string -> string option = "caml_hl_keccak256"
external raw_sha256 : string -> string option = "caml_hl_sha256"

type error =
  | Digest_backend_failure of { algorithm : string }

let pp_error fmt = function
  | Digest_backend_failure { algorithm } ->
    Stdlib.Format.fprintf fmt "OpenSSL EVP digest failed for %s" algorithm
;;

let run_digest alg fn input =
  match fn input with
  | None -> Error (Digest_backend_failure { algorithm = alg })
  | Some raw ->
    (match Bytes32.of_raw raw with
     | Ok b -> Ok b
     | Error _ -> Error (Digest_backend_failure { algorithm = alg }))
;;

let hash_keccak256 input = run_digest "KECCAK-256" raw_keccak256 input
let hash_sha256 input = run_digest "SHA2-256" raw_sha256 input
