type t =
  | Nil
  | Bool of bool
  | Int of int64
  | String of string
  | List of t list
  | Map of (string * t) list

let msgpck_of_int64 n =
  match Core.Int64.to_int n with
  | Some i -> Msgpck.Int i
  | None ->
    (match Core.Int64.( >= ) n 0L with
     | true -> Msgpck.Uint64 n
     | false -> Msgpck.Int64 n)
;;

let rec to_msgpack = function
  | Nil -> Msgpck.Nil
  | Bool b -> Msgpck.Bool b
  | Int n -> msgpck_of_int64 n
  | String s -> Msgpck.String s
  | List xs -> Msgpck.List (Core.List.map xs ~f:to_msgpack)
  | Map kvs ->
    Msgpck.Map
      (Core.List.map kvs ~f:(fun (k, v) -> (Msgpck.String k, to_msgpack v)))
;;

let pack_bytes t =
  let packed = Msgpck.String.to_string (to_msgpack t) in
  Stdlib.Bytes.to_string packed
;;

let rec to_yojson = function
  | Nil -> `Null
  | Bool b -> `Bool b
  | Int n ->
    (match Core.Int64.to_int n with
     | Some i -> `Int i
     | None -> `Intlit (Core.Int64.to_string n))
  | String s -> `String s
  | List xs -> `List (Core.List.map xs ~f:to_yojson)
  | Map kvs ->
    `Assoc (Core.List.map kvs ~f:(fun (k, v) -> (k, to_yojson v)))
;;

let rec equal a b =
  match (a, b) with
  | Nil, Nil -> true
  | Bool ba, Bool bb -> Core.Bool.equal ba bb
  | Int ia, Int ib -> Core.Int64.equal ia ib
  | String sa, String sb -> Core.String.equal sa sb
  | List xsa, List xsb -> Core.List.equal equal xsa xsb
  | Map kva, Map kvb ->
    Core.List.equal
      (fun (ka, va) (kb, vb) -> Core.String.equal ka kb && equal va vb)
      kva
      kvb
  | Nil, _
  | Bool _, _
  | Int _, _
  | String _, _
  | List _, _
  | Map _, _ -> false
;;

let pp fmt t = Yojson.Safe.pretty_print fmt (to_yojson t)
