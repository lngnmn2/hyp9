type t =
  | Primary_account
  | Vault of Hl_crypto.Address.t

let to_vault_address_opt = function
  | Primary_account -> None
  | Vault addr -> Some addr
;;

let equal a b =
  match (a, b) with
  | Primary_account, Primary_account -> true
  | Vault va, Vault vb -> Hl_crypto.Address.equal va vb
  | Primary_account, Vault _ | Vault _, Primary_account -> false
;;

let pp fmt = function
  | Primary_account -> Stdlib.Format.pp_print_string fmt "primary"
  | Vault addr -> Stdlib.Format.fprintf fmt "vault(%a)" Hl_crypto.Address.pp addr
;;
