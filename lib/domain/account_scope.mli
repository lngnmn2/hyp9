(** Explicit target account scope for Exchange actions.

    {b Representation Invariant (RI):} Closed 2-variant sum distinguishing the
    signer's own primary account from acting on behalf of a vault/subaccount.

    {b Abstraction Function (AF):} [Primary_account] maps to [vaultAddress = None];
    [Vault addr] maps to [vaultAddress = Some addr]. *)

type t =
  | Primary_account
  | Vault of Hl_crypto.Address.t

val to_vault_address_opt : t -> Hl_crypto.Address.t option
val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
