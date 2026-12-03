(** 16-byte client-assigned order identifier ([0x] + 32 hex digits).

    {b Representation Invariant (RI):} [to_hex t] is ["0x"] followed by
    exactly 32 lowercase hexadecimal characters (128-bit identifier).

    {b Abstraction Function (AF):} [t] uniquely identifies a client order
    submission across retries and cancellations.

    {b Algebraic Laws:}
    - [of_string (to_string c) = Ok c]
    - [of_int64 n |> to_string] starts with ["0x"] and has length 34 *)

type t

type error =
  | Missing_0x_prefix
  | Invalid_hex_length of { expected_chars : int; actual_chars : int }
  | Invalid_hex_char of { char : char; index : int }
  | Negative_cloid_int of { value : int64 }

val of_string : string -> (t, error) result
val of_int64 : int64 -> (t, error) result
val to_string : t -> string
val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
