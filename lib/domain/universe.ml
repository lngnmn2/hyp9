type t =
  { specs : Asset_spec.t Core.String.Map.t
  ; aliases : Coin.t Core.String.Map.t
  }

type error =
  | Unknown_asset of { name : string }
  | Alias_target_missing of { alias : string; target : Coin.t }

let pp_error fmt = function
  | Unknown_asset { name } ->
    Stdlib.Format.fprintf fmt "Unknown market asset: %S" name
  | Alias_target_missing { alias; target } ->
    Stdlib.Format.fprintf
      fmt
      "Alias %S targets missing asset %a"
      alias
      Coin.pp
      target
;;

let empty = { specs = Core.String.Map.empty; aliases = Core.String.Map.empty }

let add spec t =
  let key = Coin.to_string (Asset_spec.coin spec) in
  { specs = Core.Map.set t.specs ~key ~data:spec
  ; aliases = Core.Map.set t.aliases ~key ~data:(Asset_spec.coin spec)
  }
;;

let of_specs specs = Core.List.fold specs ~init:empty ~f:(fun acc s -> add s acc)

let add_alias ~alias ~target t =
  match Core.Map.find t.specs (Coin.to_string target) with
  | None -> Error (Alias_target_missing { alias; target })
  | Some _ -> Ok { t with aliases = Core.Map.set t.aliases ~key:alias ~data:target }
;;

let resolve_coin t coin =
  match Core.Map.find t.specs (Coin.to_string coin) with
  | Some spec -> Ok spec
  | None -> Error (Unknown_asset { name = Coin.to_string coin })
;;

let resolve_name t name =
  let open Core.Result.Let_syntax in
  let%bind target =
    match Core.Map.find t.aliases name with
    | Some coin -> Ok coin
    | None ->
      (match Core.Map.find t.specs name with
       | Some spec -> Ok (Asset_spec.coin spec)
       | None -> Error (Unknown_asset { name }))
  in
  resolve_coin t target
;;

let all_specs t = Core.Map.data t.specs
let size t = Core.Map.length t.specs
