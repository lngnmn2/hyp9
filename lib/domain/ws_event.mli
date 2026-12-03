(** Decoded Hyperliquid WebSocket event stream values.

    {b Representation Invariant (RI):} Exhaustive sum type covering heartbeat
    pongs, subscription acknowledgements, market-data snapshots, and user
    fill/order updates.

    {b Abstraction Function (AF):} Domain-typed streaming event emitted by
    decoding incoming WebSocket messages at the protocol boundary. *)

type trade_event =
  { coin : Coin.t
  ; side : Side.t
  ; price : Price.t
  ; size : Size.t
  ; time : Timestamp_ms.t
  ; hash : string
  }

type t =
  | Pong
  | Connection_established
  | Subscription_response of { channel : string }
  | All_mids of (Coin.t * Price.t) list
  | L2_book of Market_data.l2_book
  | Bbo of
      { coin : Coin.t
      ; time : Timestamp_ms.t
      ; best_bid : Market_data.l2_level option
      ; best_ask : Market_data.l2_level option
      }
  | Trades of trade_event list
  | User_fills of
      { user : Hl_crypto.Address.t
      ; is_snapshot : bool
      ; fills : Market_data.fill list
      }
  | Channel_payload of
      { channel : string
      ; summary : string
      }

val pp : Stdlib.Format.formatter -> t -> unit
