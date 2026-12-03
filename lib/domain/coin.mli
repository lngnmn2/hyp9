(** Validated trading asset / market symbol (e.g. ["BTC"], ["xyz:BTC"], ["PURR/USDC"]).

    {b Representation Invariant (RI):} Non-empty UTF-8 text without control
    characters or leading/trailing whitespace.

    {b Abstraction Function (AF):} [t] identifies a perpetual, builder-deployed
    perpetual ([dex:coin]), or spot market instrument.

    {b Algebraic Laws:}
    - [of_string (to_string c) = Ok c]
    - [dex_prefix (of_string_exn "xyz:BTC") = Some "xyz"] *)

type t

type error =
  | Empty_coin
  | Invalid_utf8 of Hl_crypto.Utf8_text.error
  | Surrounding_whitespace

val of_string : string -> (t, error) result
val to_string : t -> string
val dex_prefix : t -> string option
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
