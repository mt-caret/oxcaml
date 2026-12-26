@@ portable

(** Native SIMD operations on eight bfloat16 lanes. *)

type t = bfloat16x8#

external load : bfloat16_u array -> int -> t
  = "%caml_unboxed_float16_array_get128#"
external store : bfloat16_u array -> int -> t -> unit
  = "%caml_unboxed_float16_array_set128#"

(** Widen lanes 0 to 3 or 4 to 7, preserving all encoding bits. *)

external to_float32x4_low : t -> float32x4#
  = "caml_simd_bytecode_not_supported" "caml_bfloat16x8_to_float32x4_low"
  [@@noalloc] [@@no_effects] [@@no_coeffects]

external to_float32x4_high : t -> float32x4#
  = "caml_simd_bytecode_not_supported" "caml_bfloat16x8_to_float32x4_high"
  [@@noalloc] [@@no_effects] [@@no_coeffects]

(** Widen all eight lanes. Requires x86-64 AVX2. *)

external to_float32x8 : t -> float32x8#
  = "caml_simd_bytecode_not_supported" "caml_bfloat16x8_to_float32x8"
  [@@noalloc] [@@no_effects] [@@no_coeffects]
