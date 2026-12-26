open Stdlib_stable
module H = Float16_u
module B = Bfloat16_u

external store8 : float32_u array -> int -> float32x8# -> unit
  = "%caml_unboxed_float32_array_set256#"

external make32 : int -> float32_u -> float32_u array = "%makearray_dynamic"
external get32 : float32_u array -> int -> float32_u = "%array_safe_get"

let () =
  let h = H.Array.make 8 (H.of_bits 0) in
  let b = B.Array.make 8 (B.of_bits 0) in
  let f = make32 8 (Float32_u.of_float32 Float32.zero) in
  let bits i = Float32.to_bits (Float32_u.to_float32 (get32 f i)) in
  for k = 0 to 8191 do
    for i = 0 to 7 do
      H.Array.set h i (H.of_bits (8 * k + i));
      B.Array.set b i (B.of_bits (8 * k + i))
    done;
    let v = Float16x8.to_float32x8 (Float16x8.load h 0) in
    store8 f 0 v;
    Float16x8.store h 0 (Float16x8.of_float32x8 v);
    for i = 0 to 7 do
      let x = Float16.of_bits (8 * k + i) in
      if not (Float16.is_nan x) then (
        assert (bits i = Float32.to_bits (Float16.to_float32 x));
        assert (H.to_bits (H.Array.get h i) = 8 * k + i))
    done;
    store8 f 0 (Bfloat16x8.to_float32x8 (Bfloat16x8.load b 0));
    for i = 0 to 7 do
      assert (bits i = Int32.shift_left (Int32.of_int (8 * k + i)) 16)
    done
  done
