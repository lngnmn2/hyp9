(** Execution semantics for an order: resting/crossing limit or conditional trigger.

    {b Representation Invariant (RI):} Sum of [Limit] and [Trigger], where
    [Trigger] carries a strictly positive [trigger_price : Price.t], execution
    mode [Market_trigger | Limit_trigger], and [Take_profit | Stop_loss].

    {b Abstraction Function (AF):} Models whether an order executes as a
    standard limit order or activates when mark/oracle crosses [trigger_price]. *)

type trigger_execution =
  | Market_trigger
  | Limit_trigger

type tpsl_kind =
  | Take_profit
  | Stop_loss

type t =
  | Limit of Time_in_force.t
  | Trigger of
      { trigger_price : Price.t
      ; execution : trigger_execution
      ; tpsl : tpsl_kind
      }

val equal : t -> t -> bool
val pp : Stdlib.Format.formatter -> t -> unit
