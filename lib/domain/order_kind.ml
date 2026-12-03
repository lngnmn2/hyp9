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

let equal_trigger_execution a b =
  match (a, b) with
  | Market_trigger, Market_trigger | Limit_trigger, Limit_trigger -> true
  | Market_trigger, Limit_trigger | Limit_trigger, Market_trigger -> false
;;

let equal_tpsl_kind a b =
  match (a, b) with
  | Take_profit, Take_profit | Stop_loss, Stop_loss -> true
  | Take_profit, Stop_loss | Stop_loss, Take_profit -> false
;;

let equal a b =
  match (a, b) with
  | Limit ta, Limit tb -> Time_in_force.equal ta tb
  | ( Trigger { trigger_price = pa; execution = ea; tpsl = ka }
    , Trigger { trigger_price = pb; execution = eb; tpsl = kb } ) ->
    Price.equal pa pb
    && equal_trigger_execution ea eb
    && equal_tpsl_kind ka kb
  | Limit _, Trigger _ | Trigger _, Limit _ -> false
;;

let pp_tpsl fmt = function
  | Take_profit -> Stdlib.Format.pp_print_string fmt "tp"
  | Stop_loss -> Stdlib.Format.pp_print_string fmt "sl"
;;

let pp_exec fmt = function
  | Market_trigger -> Stdlib.Format.pp_print_string fmt "market"
  | Limit_trigger -> Stdlib.Format.pp_print_string fmt "limit"
;;

let pp fmt = function
  | Limit tif -> Stdlib.Format.fprintf fmt "Limit(%a)" Time_in_force.pp tif
  | Trigger { trigger_price; execution; tpsl } ->
    Stdlib.Format.fprintf
      fmt
      "Trigger(%a, %a @ %a)"
      pp_tpsl
      tpsl
      pp_exec
      execution
      Price.pp
      trigger_price
;;
