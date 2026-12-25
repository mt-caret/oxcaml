@@ portable

(** Boxed IEEE binary16 numbers. Arithmetic widens to binary64 and rounds
    the result to IEEE binary16 using round-to-nearest, ties-to-even. *)

type t = float16

val zero : t
val one : t
val infinity : t
val neg_infinity : t
val nan : t

val of_bits : int -> t
(** Interpret the low 16 bits verbatim, preserving NaN payloads. *)

val to_bits : t -> int
(** Return the encoding as an unsigned integer in [0..65535]. *)

val of_float : float -> t
val to_float : t -> float
val of_float32 : float32 -> t
val to_float32 : t -> float32

val neg : t -> t
val abs : t -> t
val add : t -> t -> t
val sub : t -> t -> t
val mul : t -> t -> t
val div : t -> t -> t
val sqrt : t -> t
val compare : t -> t -> int
(** Total order as for [Float.compare]. *)

val equal : t -> t -> bool
(** [equal x y] is [compare x y = 0], including for NaNs. *)

val is_nan : t -> bool
val is_finite : t -> bool
