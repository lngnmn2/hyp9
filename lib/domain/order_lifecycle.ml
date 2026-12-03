type draft
type submitted
type resting
type filled
type cancelled
type rejected

type error =
  | Fill_exceeds_remaining of { fill_size : Size.t; remaining_size : Size.t }
  | Fill_does_not_complete of { fill_size : Size.t; remaining_size : Size.t }

let pp_error fmt = function
  | Fill_exceeds_remaining { fill_size; remaining_size } ->
    Stdlib.Format.fprintf
      fmt
      "Fill size %a exceeds remaining size %a"
      Size.pp
      fill_size
      Size.pp
      remaining_size
  | Fill_does_not_complete { fill_size; remaining_size } ->
    Stdlib.Format.fprintf
      fmt
      "Complete fill %a does not match remaining size %a"
      Size.pp
      fill_size
      Size.pp
      remaining_size
;;

type 'state t =
  { intent : Order_intent.t
  ; remaining : Size.t
  ; oid_opt : int64 option
  ; nonce_opt : Timestamp_ms.t option
  ; last_fill_px_opt : Price.t option
  ; reason_opt : string option
  ; cancelled_at_opt : Timestamp_ms.t option
  }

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

let draft intent =
  { intent
  ; remaining = intent.Order_intent.size
  ; oid_opt = None
  ; nonce_opt = None
  ; last_fill_px_opt = None
  ; reason_opt = None
  ; cancelled_at_opt = None
  }
;;

let apply_transition (type src dst) (tr : (src, dst) transition) (st : src t)
  : (dst t, error) result
  =
  match tr with
  | Submit { nonce } -> Ok { st with nonce_opt = Some nonce }
  | Ack_resting { oid } -> Ok { st with oid_opt = Some oid }
  | Ack_filled { oid; fill_price } ->
    Ok { st with oid_opt = Some oid; last_fill_px_opt = Some fill_price }
  | Ack_rejected { reason } -> Ok { st with reason_opt = Some reason }
  | Partial_fill { fill_size; fill_price } ->
    (match Size.sub st.remaining fill_size with
     | Ok next_remaining ->
       Ok
         { st with
           remaining = next_remaining
         ; last_fill_px_opt = Some fill_price
         }
     | Error _ ->
       Error (Fill_exceeds_remaining { fill_size; remaining_size = st.remaining }))
  | Complete_fill { fill_size; fill_price } ->
    (match Size.equal fill_size st.remaining with
     | true -> Ok { st with last_fill_px_opt = Some fill_price }
     | false ->
       Error (Fill_does_not_complete { fill_size; remaining_size = st.remaining }))
  | Cancel { cancelled_at } -> Ok { st with cancelled_at_opt = Some cancelled_at }
;;

let intent t = t.intent
let submitted_nonce t = t.nonce_opt
let remaining_size t = t.remaining

let oid t =
  match t.oid_opt with
  | Some o -> o
  | None -> 0L
;;

let filled_oid t =
  match t.oid_opt with
  | Some o -> o
  | None -> 0L
;;

let last_fill_price t = t.last_fill_px_opt
let cancelled_at t = t.cancelled_at_opt

let rejection_reason t =
  match t.reason_opt with
  | Some r -> r
  | None -> ""
;;
