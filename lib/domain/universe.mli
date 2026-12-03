(** Immutable market universe mapping asset names and aliases to [Asset_spec.t].

    {b Representation Invariant (RI):} Every alias in [aliases] resolves to an
    entry present in [specs].

    {b Abstraction Function (AF):} Pure lookup dictionary from user-facing
    market names (e.g. ["BTC"] or ["PURR/USDC"]) to canonical [Asset_spec.t].

    {b Algebraic Laws:}
    - [find (add spec empty) (Asset_spec.coin spec) = Some spec] *)

type t

type error =
  | Unknown_asset of { name : string }
  | Alias_target_missing of { alias : string; target : Coin.t }

val empty : t
val of_specs : Asset_spec.t list -> t
val add : Asset_spec.t -> t -> t
val add_alias : alias:string -> target:Coin.t -> t -> (t, error) result
val resolve_coin : t -> Coin.t -> (Asset_spec.t, error) result
val resolve_name : t -> string -> (Asset_spec.t, error) result
val all_specs : t -> Asset_spec.t list
val size : t -> int
val pp_error : Stdlib.Format.formatter -> error -> unit
