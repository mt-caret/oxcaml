open Stdlib_stable

(* The same raw vector transfer works for both formats. BF16 data uses
   integer lanes because binary16 vector arithmetic would reinterpret it. *)
external load_half : float16_u array -> int -> float16x8#
  = "%caml_unboxed_float16_array_get128#"

external store_half : float16_u array -> int -> float16x8# -> unit
  = "%caml_unboxed_float16_array_set128#"

external load_bf : bfloat16_u array -> int -> int16x8#
  = "%caml_unboxed_float16_array_get128#"

external store_bf : bfloat16_u array -> int -> int16x8# -> unit
  = "%caml_unboxed_float16_array_set128#"

let () =
  let module H = Float16_u in
  let module B = Bfloat16_u in
  let h = H.Array.make 10 (H.of_bits 0) in
  let b = B.Array.make 10 (B.of_bits 0) in
  for i = 0 to 7 do
    H.Array.set h i (H.of_bits (0x7c01 + i));
    B.Array.set b i (B.of_bits (0xff81 + i))
  done;
  store_half h 1 (load_half h 0);
  store_bf b 2 (load_bf b 0);
  for i = 0 to 7 do
    assert (H.to_bits (H.Array.get h (i + 1)) = 0x7c01 + i);
    assert (B.to_bits (B.Array.get b (i + 2)) = 0xff81 + i)
  done;
  match store_half h 3 (load_half h 0) with
  | exception Invalid_argument _ -> ()
  | () -> assert false
