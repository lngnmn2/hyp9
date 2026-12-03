type t =
  | Exchange_oid of int64
  | Client_oid of Cloid.t

let compare a b =
  match (a, b) with
  | Exchange_oid oa, Exchange_oid ob -> Core.Int64.compare oa ob
  | Client_oid ca, Client_oid cb -> Cloid.compare ca cb
  | Exchange_oid _, Client_oid _ -> -1
  | Client_oid _, Exchange_oid _ -> 1
;;

let equal a b = Core.Int.equal (compare a b) 0

let pp fmt = function
  | Exchange_oid oid -> Stdlib.Format.fprintf fmt "#%Ld" oid
  | Client_oid cloid -> Cloid.pp fmt cloid
;;
