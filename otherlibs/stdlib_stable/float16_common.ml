[@@@ocaml.flambda_o3]

(* The two formats share a layout and an array representation. Only bit
   transfers use the register carrier. All numerical operations go through
   the conversion functions for the appropriate format. *)
module Make (F : sig
  type boxed : immutable_data
  type t : float16 mod everything

  val box_bits : int -> boxed @@ portable
  val encode : float -> int @@ portable
  val decode : int -> float @@ portable
  val of_float32 : float32 -> int @@ portable
  val to_float32 : int -> float32 @@ portable
end) =
struct
  external unbox_bits : F.boxed -> int @@ portable =
    "caml_float16_to_bits" [@@noalloc]

  module Unboxed = struct
    type t = F.t

    external of_raw : float32_u -> t @@ portable = "%float16_of_float32_bits"
    external to_raw : t -> float32_u @@ portable = "%float16_to_float32_bits"

    external box : float# -> float @@ portable = "%box_float"
    external unbox : float -> float# @@ portable = "%unbox_float"

    let[@inline always] of_bits bits =
      Float32_u.of_float32 (Float32.of_bits (Int32.of_int (bits land 0xffff)))
      |> of_raw

    let[@inline always] to_bits x =
      Int32.to_int (Float32.to_bits (Float32_u.to_float32 (to_raw x)))
      land 0xffff

    let[@inline always] of_boxed x = of_bits (unbox_bits x)
    let[@inline always] to_boxed x = F.box_bits (to_bits x)
    let[@inline always] of_float x = of_bits (F.encode (box x))
    let[@inline always] to_float x = unbox (F.decode (to_bits x))

    let[@inline always] of_float32 x =
      of_bits (F.of_float32 (Float32_u.to_float32 x))

    let[@inline always] to_float32 x =
      Float32_u.of_float32 (F.to_float32 (to_bits x))

    let[@inline always] neg x = of_bits (to_bits x lxor 0x8000)
    let[@inline always] abs x = of_bits (to_bits x land 0x7fff)
    let[@inline always] widen x = F.decode (to_bits x)
    let[@inline always] narrow x = of_bits (F.encode x)
    let add x y = narrow (widen x +. widen y)
    let sub x y = narrow (widen x -. widen y)
    let mul x y = narrow (widen x *. widen y)
    let div x y = narrow (widen x /. widen y)
    let sqrt x = narrow (sqrt (widen x))
    let compare x y = Float.compare (widen x) (widen y)
    let equal x y = compare x y = 0
    let is_nan x = Float.is_nan (widen x)
    let is_finite x = Float.is_finite (widen x)

    module Array = struct
      external length : t array -> int @@ portable = "%array_length"
      external get : t array -> int -> t @@ portable = "%array_safe_get"
      external set : t array -> int -> t -> unit @@ portable = "%array_safe_set"
      external make : int -> t -> t array @@ portable = "%makearray_dynamic"
    end
  end

  module Boxed = struct
    type t = F.boxed

    let of_bits = F.box_bits
    let to_bits = unbox_bits
    let of_float x = of_bits (F.encode x)
    let to_float x = F.decode (to_bits x)
    let of_float32 x = of_bits (F.of_float32 x)
    let to_float32 x = F.to_float32 (to_bits x)
    let neg x = of_bits (to_bits x lxor 0x8000)
    let abs x = of_bits (to_bits x land 0x7fff)
    let add x y = of_float (to_float x +. to_float y)
    let sub x y = of_float (to_float x -. to_float y)
    let mul x y = of_float (to_float x *. to_float y)
    let div x y = of_float (to_float x /. to_float y)
    let sqrt x = of_float (sqrt (to_float x))
    let compare x y = Float.compare (to_float x) (to_float y)
    let equal x y = compare x y = 0
    let is_nan x = Float.is_nan (to_float x)
    let is_finite x = Float.is_finite (to_float x)
    let zero = of_bits 0
    let one = of_float 1.
    let infinity = of_float infinity
    let neg_infinity = of_float neg_infinity
    let nan = of_float nan
  end
end

module Binary16 = Make (struct
  type boxed = float16
  type t = float16_u

  external box_bits : int -> boxed @@ portable = "caml_float16_of_bits"

  external encode : (float [@unboxed]) -> (int [@untagged]) @@ portable
    = "caml_float16_of_double_bytecode" "caml_float16_of_double" [@@noalloc]

  external decode : (int [@untagged]) -> (float [@unboxed]) @@ portable
    = "caml_double_of_float16_bytecode" "caml_double_of_float16" [@@noalloc]

  let of_float32 x = encode (Float32.to_float x)
  let to_float32 bits = Float32.of_float (decode bits)
end)

module Bfloat16 = Make (struct
  type boxed = bfloat16
  type t = bfloat16_u

  external box_bits : int -> boxed @@ portable = "caml_bfloat16_of_bits"

  external encode : (float [@unboxed]) -> (int [@untagged]) @@ portable
    = "caml_bfloat16_of_double_bytecode" "caml_bfloat16_of_double" [@@noalloc]

  let to_float32 bits =
    Float32.of_bits (Int32.shift_left (Int32.of_int bits) 16)
  let decode bits = Float32.to_float (to_float32 bits)

  (* Round to nearest, ties to even. Quiet NaNs before truncating so a NaN
     whose payload is entirely in the low bits cannot become infinity. *)
  let of_float32 x =
    let bits = Int32.to_int (Float32.to_bits x) land 0xffff_ffff in
    let hi = bits lsr 16 in
    if bits land 0x7fff_ffff > 0x7f80_0000 then hi lor 0x40
    else (bits + 0x7fff + (hi land 1)) lsr 16
end)
