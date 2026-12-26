@@ portable

(** Unboxed IEEE binary16 numbers. Arithmetic widens to binary64 and rounds
    the result to IEEE binary16 using round-to-nearest, ties-to-even. *)

type t = float16_u

val of_float16 : float16 -> t
val to_float16 : t -> float16

val of_bits : int -> t
(** Interpret the low 16 bits verbatim, preserving NaN payloads. *)

val to_bits : t -> int
(** Return the encoding as an unsigned integer in [0..65535]. *)

val of_float : float# -> t
val to_float : t -> float#
val of_float32 : float32_u -> t
val to_float32 : t -> float32_u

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

module Array : sig
  val length : t array -> int
  val get : t array -> int -> t
  val set : t array -> int -> t -> unit
  val make : int -> t -> t array

  val blit_to_float32 :
    src:t array -> src_pos:int -> dst:float32_u array -> dst_pos:int ->
    len:int -> unit
  (** Widen [len] values. All offsets and lengths count elements.
      Invalid ranges raise [Invalid_argument] before writing any elements. *)

  val blit_from_float32 :
    src:float32_u array -> src_pos:int -> dst:t array -> dst_pos:int ->
    len:int -> unit
  (** Narrow [len] values with round-to-nearest, ties-to-even. *)
end
