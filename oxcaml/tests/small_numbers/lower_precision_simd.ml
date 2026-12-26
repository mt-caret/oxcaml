open Stdlib_stable

external store4 : float32_u array -> int -> float32x4# -> unit
  = "%caml_unboxed_float32_array_set128#"

external make32 : int -> float32_u -> float32_u array = "%makearray_dynamic"
external get32 : float32_u array -> int -> float32_u = "%array_safe_get"

let () =
  let module H = Float16_u in
  let module B = Bfloat16_u in
  let h = H.Array.make 10 (H.of_bits 0) in
  let b = B.Array.make 10 (B.of_bits 0) in
  for i = 0 to 7 do
    H.Array.set h i (H.of_bits (0x7c01 + i));
    B.Array.set b i (B.of_bits (0xff81 + i))
  done;
  Float16x8.store h 1 (Float16x8.load h 0);
  Bfloat16x8.store b 2 (Bfloat16x8.load b 0);
  for i = 0 to 7 do
    assert (H.to_bits (H.Array.get h (i + 1)) = 0x7c01 + i);
    assert (B.to_bits (B.Array.get b (i + 2)) = 0xff81 + i)
  done;
  let f = make32 8 (Float32_u.of_float32 Float32.zero) in
  let v = Bfloat16x8.load b 2 in
  store4 f 0 (Bfloat16x8.to_float32x4_low v);
  store4 f 4 (Bfloat16x8.to_float32x4_high v);
  for i = 0 to 7 do
    let bits = Float32.to_bits (Float32_u.to_float32 (get32 f i)) in
    assert (bits = Int32.shift_left (Int32.of_int (0xff81 + i)) 16)
  done;
  match Float16x8.store h 3 (Float16x8.load h 0) with
  | exception Invalid_argument _ -> ()
  | () -> assert false
