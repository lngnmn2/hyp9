type t =
  | Perp of int
  | Spot of int
  | Builder_perp of
      { dex_offset : int
      ; local_index : int
      }

type error =
  | Negative_asset_index of { index : int }
  | Invalid_spot_index of { index : int }
  | Invalid_builder_offset of { dex_offset : int; local_index : int }

let pp_error fmt = function
  | Negative_asset_index { index } ->
    Stdlib.Format.fprintf fmt "Asset index must be non-negative, got %d" index
  | Invalid_spot_index { index } ->
    Stdlib.Format.fprintf fmt "Spot asset index out of range: %d" index
  | Invalid_builder_offset { dex_offset; local_index } ->
    Stdlib.Format.fprintf
      fmt
      "Invalid builder perp offset (%d) / local index (%d)"
      dex_offset
      local_index
;;

let of_int index =
  match index < 0 with
  | true -> Error (Negative_asset_index { index })
  | false ->
    (match index < 10_000 with
     | true -> Ok (Perp index)
     | false ->
       (match index < 110_000 with
        | true -> Ok (Spot (index - 10_000))
        | false ->
          let rel = index - 110_000 in
          let dex_offset = 110_000 + (rel / 10_000 * 10_000) in
          let local_index = rel mod 10_000 in
          Ok (Builder_perp { dex_offset; local_index })))
;;

let to_int = function
  | Perp i -> i
  | Spot i -> 10_000 + i
  | Builder_perp { dex_offset; local_index } -> dex_offset + local_index
;;

let is_spot = function
  | Spot _ -> true
  | Perp _ | Builder_perp _ -> false
;;

let compare a b = Core.Int.compare (to_int a) (to_int b)
let equal a b = Core.Int.equal (to_int a) (to_int b)
let pp fmt t = Stdlib.Format.fprintf fmt "Asset#%d" (to_int t)
