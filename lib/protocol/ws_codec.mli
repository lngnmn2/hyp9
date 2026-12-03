(** Hyperliquid WebSocket message encoder ([subscribe], [unsubscribe], [ping])
    and streaming frame decoder.

    {b Representation Invariant (RI):} Produces JSON frames matching
    [hyperliquid/websocket_manager.py] and decodes incoming frames into
    [Hl_domain.Ws_event.t]. *)

val encode_ping : Yojson.Safe.t
val encode_subscription : Hl_domain.Ws_subscription.t -> Yojson.Safe.t
val encode_subscribe : Hl_domain.Ws_subscription.t -> Yojson.Safe.t
val encode_unsubscribe : Hl_domain.Ws_subscription.t -> Yojson.Safe.t

val decode_message :
  string -> (Hl_domain.Ws_event.t, Info_codec.decode_error) result
