type t =
  { coeff : Z.t
  ; scale : int
  }

type sign =
  | Negative
  | Zero
  | Positive

type error =
  | Empty_input
  | Invalid_decimal_syntax of { raw : string }
  | Negative_scale of { scale : int }
  | Division_by_zero
  | Inexact_rounding of { raw : string }
  | Int64_overflow of { raw : string }

let pp_error fmt = function
  | Empty_input -> Stdlib.Format.pp_print_string fmt "Decimal input is empty"
  | Invalid_decimal_syntax { raw } ->
    Stdlib.Format.fprintf fmt "Invalid decimal syntax: %S" raw
  | Negative_scale { scale } ->
    Stdlib.Format.fprintf fmt "Negative decimal scale: %d" scale
  | Division_by_zero -> Stdlib.Format.pp_print_string fmt "Division by zero"
  | Inexact_rounding { raw } ->
    Stdlib.Format.fprintf fmt "Inexact decimal rounding for %s" raw
  | Int64_overflow { raw } ->
    Stdlib.Format.fprintf fmt "Decimal %s overflows int64" raw
;;

let ten = Z.of_int 10

let rec pow10 n =
  match n <= 0 with
  | true -> Z.one
  | false -> Z.mul ten (pow10 (n - 1))
;;

let rec normalize_pos coeff scale =
  match scale <= 0 with
  | true -> { coeff = Z.mul coeff (pow10 (-scale)); scale = 0 }
  | false ->
    let q, r = Z.ediv_rem coeff ten in
    (match Z.equal r Z.zero with
     | true -> normalize_pos q (scale - 1)
     | false -> { coeff; scale })
;;

let normalize coeff scale =
  match Z.equal coeff Z.zero with
  | true -> { coeff = Z.zero; scale = 0 }
  | false -> normalize_pos coeff scale
;;

let zero = { coeff = Z.zero; scale = 0 }
let one = { coeff = Z.one; scale = 0 }
let of_int n = normalize (Z.of_int n) 0
let of_int64 n = normalize (Z.of_int64 n) 0

let is_ascii_digit = function
  | '0' .. '9' -> true
  | _ -> false
;;

let all_digits s =
  Core.String.for_all s ~f:is_ascii_digit
;;

let parse_unsigned_mantissa raw body =
  match Core.String.split body ~on:'.' with
  | [ int_part ] ->
    (match (not (Core.String.is_empty int_part)) && all_digits int_part with
     | true -> Ok (Z.of_string int_part, 0)
     | false -> Error (Invalid_decimal_syntax { raw }))
  | [ int_part; frac_part ] ->
    let valid_parts =
      ((not (Core.String.is_empty int_part)) || not (Core.String.is_empty frac_part))
      && all_digits int_part
      && all_digits frac_part
    in
    (match valid_parts with
     | false -> Error (Invalid_decimal_syntax { raw })
     | true ->
       let combined = int_part ^ frac_part in
       Ok (Z.of_string combined, Core.String.length frac_part))
  | _ -> Error (Invalid_decimal_syntax { raw })
;;

let split_sign raw =
  match Core.String.is_prefix raw ~prefix:"-" with
  | true -> (Negative, Core.String.drop_prefix raw 1)
  | false ->
    (match Core.String.is_prefix raw ~prefix:"+" with
     | true -> (Positive, Core.String.drop_prefix raw 1)
     | false -> (Positive, raw))
;;

let split_exponent raw body =
  let parts =
    Core.String.split_on_chars body ~on:[ 'e'; 'E' ]
  in
  match parts with
  | [ mant ] -> Ok (mant, 0)
  | [ mant; exp_s ] ->
    (match Core.Int.of_string_opt exp_s with
     | Some exp -> Ok (mant, exp)
     | None -> Error (Invalid_decimal_syntax { raw }))
  | _ -> Error (Invalid_decimal_syntax { raw })
;;

let of_string raw_input =
  let raw = Core.String.strip raw_input in
  match Core.String.is_empty raw with
  | true -> Error Empty_input
  | false ->
    let sgn, unsigned = split_sign raw in
    let open Core.Result.Let_syntax in
    let%bind mant_str, exp = split_exponent raw unsigned in
    let%map coeff_abs, frac_scale = parse_unsigned_mantissa raw mant_str in
    let signed_coeff =
      match sgn with
      | Negative -> Z.neg coeff_abs
      | Zero | Positive -> coeff_abs
    in
    normalize signed_coeff (frac_scale - exp)
;;

let to_string t =
  match Z.equal t.coeff Z.zero with
  | true -> "0"
  | false ->
    let prefix =
      match Z.lt t.coeff Z.zero with
      | true -> "-"
      | false -> ""
    in
    let digits = Z.to_string (Z.abs t.coeff) in
    (match Core.Int.equal t.scale 0 with
     | true -> prefix ^ digits
     | false ->
       let len = Core.String.length digits in
       (match len <= t.scale with
        | true ->
          let zeros = Core.String.make (t.scale - len) '0' in
          prefix ^ "0." ^ zeros ^ digits
        | false ->
          let split_at = len - t.scale in
          let int_part = Core.String.prefix digits split_at in
          let frac_part = Core.String.drop_prefix digits split_at in
          prefix ^ int_part ^ "." ^ frac_part))
;;

let to_wire_string t =
  match t.scale > 8 with
  | true -> Error (Inexact_rounding { raw = to_string t })
  | false -> Ok (to_string t)
;;

let to_scaled_int64 ~scale t =
  match scale < 0 with
  | true -> Error (Negative_scale { scale })
  | false ->
    let diff = scale - t.scale in
    (match diff < 0 with
     | true -> Error (Inexact_rounding { raw = to_string t })
     | false ->
       let scaled = Z.mul t.coeff (pow10 diff) in
       (match Z.fits_int64 scaled with
        | true -> Ok (Z.to_int64 scaled)
        | false -> Error (Int64_overflow { raw = to_string t })))
;;

let sign t =
  match Z.compare t.coeff Z.zero with
  | c when c < 0 -> Negative
  | 0 -> Zero
  | _ -> Positive
;;

let neg t = { t with coeff = Z.neg t.coeff }
let abs t = { t with coeff = Z.abs t.coeff }

let align a b =
  let max_scale = Core.Int.max a.scale b.scale in
  let ca = Z.mul a.coeff (pow10 (max_scale - a.scale)) in
  let cb = Z.mul b.coeff (pow10 (max_scale - b.scale)) in
  (ca, cb, max_scale)
;;

let add a b =
  let ca, cb, s = align a b in
  normalize (Z.add ca cb) s
;;

let sub a b =
  let ca, cb, s = align a b in
  normalize (Z.sub ca cb) s
;;

let mul a b = normalize (Z.mul a.coeff b.coeff) (a.scale + b.scale)

let compare a b =
  let ca, cb, _ = align a b in
  Z.compare ca cb
;;

let equal a b = Core.Int.equal (compare a b) 0

let round_half_even_quotient num den =
  let q, r = Z.ediv_rem (Z.abs num) den in
  let two_r = Z.mul (Z.of_int 2) r in
  let rounded_abs =
    match Z.compare two_r den with
    | c when c > 0 -> Z.add q Z.one
    | c when c < 0 -> q
    | _ ->
      let is_odd = Z.equal (Z.rem q (Z.of_int 2)) Z.one in
      (match is_odd with
       | true -> Z.add q Z.one
       | false -> q)
  in
  match Z.lt num Z.zero with
  | true -> Z.neg rounded_abs
  | false -> rounded_abs
;;

let div_round ~scale a b =
  match scale < 0 with
  | true -> Error (Negative_scale { scale })
  | false ->
    (match Z.equal b.coeff Z.zero with
     | true -> Error Division_by_zero
     | false ->
       let shift = scale + b.scale - a.scale in
       let num, den =
         match shift >= 0 with
         | true -> (Z.mul a.coeff (pow10 shift), b.coeff)
         | false -> (a.coeff, Z.mul b.coeff (pow10 (-shift)))
       in
       let den_pos = Z.abs den in
       let signed_num =
         match Z.lt den Z.zero with
         | true -> Z.neg num
         | false -> num
       in
       Ok (normalize (round_half_even_quotient signed_num den_pos) scale))
;;

let round_decimals ~decimals t =
  match decimals < 0 with
  | true -> Error (Negative_scale { scale = decimals })
  | false ->
    (match t.scale <= decimals with
     | true -> Ok t
     | false ->
       let drop = t.scale - decimals in
       let q = round_half_even_quotient t.coeff (pow10 drop) in
       Ok (normalize q decimals))
;;

let round_sig_figs ~sig_figs t =
  match sig_figs <= 0 with
  | true -> Error (Negative_scale { scale = sig_figs })
  | false ->
    (match Z.equal t.coeff Z.zero with
     | true -> Ok zero
     | false ->
       let digits_len = Core.String.length (Z.to_string (Z.abs t.coeff)) in
       (match digits_len <= sig_figs with
        | true -> Ok t
        | false ->
          let drop = digits_len - sig_figs in
          let q = round_half_even_quotient t.coeff (pow10 drop) in
          Ok (normalize q (t.scale - drop))))
;;

let pp fmt t = Stdlib.Format.pp_print_string fmt (to_string t)
