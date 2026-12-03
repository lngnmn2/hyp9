type t = string

type error =
  | Invalid_utf8 of { byte_offset : int }
  | Forbidden_control_char of { code_point : int }

type normalization_form =
  | Nfc
  | Nfd
  | Nfkc
  | Nfkd

let empty = ""
let to_string t = t
let equal = Core.String.equal
let compare = Core.String.compare
let pp fmt t = Stdlib.Format.pp_print_string fmt t

let pp_error fmt = function
  | Invalid_utf8 { byte_offset } ->
    Stdlib.Format.fprintf fmt "Invalid UTF-8 at byte offset %d" byte_offset
  | Forbidden_control_char { code_point } ->
    Stdlib.Format.fprintf fmt "Forbidden control character U+%04X" code_point
;;

let is_forbidden_control u =
  let cp = Stdlib.Uchar.to_int u in
  match cp < 0x20 with
  | true ->
    (match cp with
     | 0x09 | 0x0A | 0x0D -> false
     | _ -> true)
  | false ->
    (match cp = 0x7F with
     | true -> true
     | false -> Core.Int.between cp ~low:0x80 ~high:0x9F)
;;

let decode_uchars raw =
  let step acc pos = function
    | `Malformed _ ->
      (match acc with
       | Error _ as err -> err
       | Ok _ -> Error (Invalid_utf8 { byte_offset = pos }))
    | `Uchar u ->
      (match acc with
       | Error _ as err -> err
       | Ok xs ->
         (match is_forbidden_control u with
          | true ->
            Error (Forbidden_control_char { code_point = Stdlib.Uchar.to_int u })
          | false -> Ok (u :: xs)))
  in
  let open Core.Result.Let_syntax in
  let%map rev_uchars = Uutf.String.fold_utf_8 step (Ok []) raw in
  Core.List.rev rev_uchars
;;

let encode_uchars uchars =
  let buf = Stdlib.Buffer.create (Core.List.length uchars * 2) in
  let () = Core.List.iter uchars ~f:(Uutf.Buffer.add_utf_8 buf) in
  Stdlib.Buffer.contents buf
;;

let of_string raw =
  let open Core.Result.Let_syntax in
  let%map _uchars = decode_uchars raw in
  raw
;;

let uunf_form = function
  | Nfc -> `NFC
  | Nfd -> `NFD
  | Nfkc -> `NFKC
  | Nfkd -> `NFKD
;;

let rec drain_uunf norm acc =
  match Uunf.add norm `Await with
  | `Uchar u -> drain_uunf norm (u :: acc)
  | `Await | `End -> acc
;;

let normalize form t =
  let uchars =
    match decode_uchars t with
    | Ok xs -> xs
    | Error _ -> []
  in
  let norm = Uunf.create (uunf_form form) in
  let step acc u =
    match Uunf.add norm (`Uchar u) with
    | `Uchar out -> drain_uunf norm (out :: acc)
    | `Await | `End -> acc
  in
  let mid_acc = Core.List.fold uchars ~init:[] ~f:step in
  let final_rev =
    match Uunf.add norm `End with
    | `Uchar out -> drain_uunf norm (out :: mid_acc)
    | `Await | `End -> mid_acc
  in
  encode_uchars (Core.List.rev final_rev)
;;

let char_length t =
  match decode_uchars t with
  | Ok xs -> Core.List.length xs
  | Error _ -> 0
;;

let is_empty t = Core.Int.equal (Core.String.length t) 0
