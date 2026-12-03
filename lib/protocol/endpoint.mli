(** Network URL mapping for Hyperliquid REST and WebSocket clusters.

    {b Representation Invariant (RI):} Total mapping from [Chain_environment.t].

    {b Abstraction Function (AF):} Translates logical [Chain_environment.t] to
    concrete HTTPS [/info], [/exchange], and WebSocket endpoints. *)

val base_url : Hl_domain.Chain_environment.t -> string
val info_url : Hl_domain.Chain_environment.t -> string
val exchange_url : Hl_domain.Chain_environment.t -> string
val ws_url : Hl_domain.Chain_environment.t -> string
