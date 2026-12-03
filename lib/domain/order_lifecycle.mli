(** Type-level Finite State Machine (FSM) for an order's lifecycle.

    Phantom state tags enforce at compile time that illegal transitions (such as
    cancelling a [Draft] order or filling a [Cancelled] order) fail to
    type-check. A GADT transition algebra [('src, 'dst) transition] encodes
    every legal transition, and [apply_transition] is a pure transducer.

    {b State Machine Graph:}
    - [draft -> submitted] ([Submit])
    - [submitted -> resting] ([Ack_resting])
    - [submitted -> filled] ([Ack_filled])
    - [submitted -> rejected] ([Ack_rejected])
    - [resting -> resting] ([Partial_fill])
    - [resting -> filled] ([Complete_fill])
    - [resting -> cancelled] ([Cancel]) *)

type draft
type submitted
type resting
type filled
type cancelled
type rejected

type 'state t

type error =
  | Fill_exceeds_remaining of { fill_size : Size.t; remaining_size : Size.t }
  | Fill_does_not_complete of { fill_size : Size.t; remaining_size : Size.t }

type (_, _) transition =
  | Submit : { nonce : Timestamp_ms.t } -> (draft, submitted) transition
  | Ack_resting : { oid : int64 } -> (submitted, resting) transition
  | Ack_filled :
      { oid : int64
      ; fill_price : Price.t
      }
      -> (submitted, filled) transition
  | Ack_rejected : { reason : string } -> (submitted, rejected) transition
  | Partial_fill :
      { fill_size : Size.t
      ; fill_price : Price.t
      }
      -> (resting, resting) transition
  | Complete_fill :
      { fill_size : Size.t
      ; fill_price : Price.t
      }
      -> (resting, filled) transition
  | Cancel : { cancelled_at : Timestamp_ms.t } -> (resting, cancelled) transition

val draft : Order_intent.t -> draft t
val apply_transition : ('src, 'dst) transition -> 'src t -> ('dst t, error) result
val intent : 'state t -> Order_intent.t
val submitted_nonce : submitted t -> Timestamp_ms.t option
val remaining_size : resting t -> Size.t
val oid : resting t -> int64
val filled_oid : filled t -> int64
val last_fill_price : filled t -> Price.t option
val cancelled_at : cancelled t -> Timestamp_ms.t option
val rejection_reason : rejected t -> string
val pp_error : Stdlib.Format.formatter -> error -> unit
