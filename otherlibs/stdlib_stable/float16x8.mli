@@ portable

(** Native SIMD operations on eight binary16 lanes. *)

type t = float16x8#

external load : float16_u array -> int -> t
  = "%caml_unboxed_float16_array_get128#"
external store : float16_u array -> int -> t -> unit
  = "%caml_unboxed_float16_array_set128#"

(** These conversions require x86-64 F16C and AVX. Narrowing rounds
    to nearest, ties to even. For portable code use [Float16_u.Array]. *)

external to_float32x8 : t -> float32x8#
  = "caml_simd_bytecode_not_supported" "caml_float16x8_to_float32x8"
  [@@noalloc] [@@no_effects] [@@no_coeffects]

external of_float32x8 : float32x8# -> t
  = "caml_simd_bytecode_not_supported" "caml_float16x8_of_float32x8"
  [@@noalloc] [@@no_effects] [@@no_coeffects]
