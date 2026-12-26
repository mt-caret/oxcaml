type t = float16x8#

external load : float16_u array -> int -> t @@ portable
  = "%caml_unboxed_float16_array_get128#"
external store : float16_u array -> int -> t -> unit @@ portable
  = "%caml_unboxed_float16_array_set128#"

(* These conversions require x86-64 F16C and AVX. Narrowing rounds
    to nearest, ties to even. For portable code use [Float16_u.Array]. *)

external to_float32x8 : t -> float32x8# @@ portable
  = "caml_simd_bytecode_not_supported" "caml_float16x8_to_float32x8"
  [@@noalloc] [@@no_effects] [@@no_coeffects]

external of_float32x8 : float32x8# -> t @@ portable
  = "caml_simd_bytecode_not_supported" "caml_float16x8_of_float32x8"
  [@@noalloc] [@@no_effects] [@@no_coeffects]
