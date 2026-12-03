(** Validated, normalized UTF-8 text.

    {b Representation Invariant (RI):} Every value [t] holds a well-formed UTF-8
    byte sequence containing no Unicode scalar decoding errors and no ASCII/C0
    control characters other than horizontal tab, newline, or carriage return
    when explicitly permitted; [to_string t] is valid UTF-8.

    {b Abstraction Function (AF):} [t] represents the finite sequence of Unicode
    scalar values obtained by decoding [to_string t] as UTF-8.

    {b Algebraic Laws:}
    - [of_string (to_string t) = Ok t]
    - [normalize form (normalize form t) = normalize form t] (idempotence)
    - [equal a b] iff [String.equal (to_string a) (to_string b)] *)

type t

type error =
  | Invalid_utf8 of { byte_offset : int }
  | Forbidden_control_char of { code_point : int }

type normalization_form =
  | Nfc
  | Nfd
  | Nfkc
  | Nfkd

val of_string : string -> (t, error) result
(** [of_string raw] validates [raw] as well-formed UTF-8 without disallowed
    control characters. *)

val empty : t
(** The empty UTF-8 text value. *)

val to_string : t -> string
(** [to_string t] returns the underlying valid UTF-8 string. *)

val normalize : normalization_form -> t -> t
(** [normalize form t] returns [t] normalized to Unicode [form] via [Uunf]. *)

val char_length : t -> int
(** [char_length t] is the count of Unicode scalar values in [t]. *)

val is_empty : t -> bool
(** [is_empty t] is [true] iff [char_length t = 0]. *)

val equal : t -> t -> bool
val compare : t -> t -> int
val pp : Stdlib.Format.formatter -> t -> unit
val pp_error : Stdlib.Format.formatter -> error -> unit
