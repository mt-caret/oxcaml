open Stdlib_stable
module H = Float16_u
module B = Bfloat16_u

type ('a : float16) cell = { mutable data : 'a }

let[@inline never] pass (type a : float16) (x : a) = x

let () =
  let halfs = H.Array.make 9 (H.of_bits 0) in
  let bfs = B.Array.make 9 (B.of_bits 0) in
  assert (H.Array.length halfs = 9);
  assert (B.Array.length bfs = 9);
  assert (H.to_bits (H.Array.get halfs 0) = 0);
  for i = 0 to 65535 do
    let h = pass (H.of_bits i) in
    let b = pass (B.of_bits i) in
    H.Array.set halfs (i mod 9) h;
    B.Array.set bfs (i mod 9) b;
    assert (H.to_bits (H.Array.get halfs (i mod 9)) = i);
    assert (B.to_bits (B.Array.get bfs (i mod 9)) = i);
    assert (Float16.to_bits (H.to_float16 h) = i);
    assert (Bfloat16.to_bits (B.to_bfloat16 b) = i);
    if not (H.is_nan h) then
      assert (H.to_bits (H.of_float32 (H.to_float32 h)) = i);
    if not (B.is_nan b) then
      assert (B.to_bits (B.of_float32 (B.to_float32 b)) = i)
  done

let roundtrip x = Marshal.from_string (Marshal.to_string x []) 0

let check_boxing of_bits to_bits nan1 nan2 =
  let zero = of_bits 0 in
  let minus_zero = of_bits 0x8000 in
  let nan = of_bits nan1 in
  assert (minus_zero = zero);
  assert (Hashtbl.hash minus_zero = Hashtbl.hash zero);
  assert (nan <> nan);
  assert (compare nan zero < 0);
  assert (compare nan (of_bits nan2) = 0);
  assert (Hashtbl.hash nan = Hashtbl.hash (of_bits nan2));
  assert (to_bits (roundtrip nan) = nan1);
  assert (to_bits (roundtrip minus_zero) = 0x8000)

(* All adjacent finite values and their midpoints are exactly representable
   in binary64. Test the nearest binary64 values on both sides of every tie.
   Rounding through binary32 would fail here. *)
let check_rounding decode encode infinity_bits overflow =
  for i = 0 to infinity_bits - 2 do
    let mid = (decode i +. decode (i + 1)) *. 0.5 in
    let even = i + (i land 1) in
    assert (encode mid = even);
    assert (encode (-.mid) = (even lor 0x8000));
    assert (encode (Float.next_after mid infinity) = i + 1);
    assert (encode (Float.next_after mid neg_infinity) = i)
  done;
  assert (encode overflow = infinity_bits);
  assert (encode (Float.next_after overflow 0.) = infinity_bits - 1)

let expect_bounds f =
  match f () with
  | exception Invalid_argument _ -> ()
  | () -> assert false

let () =
  check_boxing Float16.of_bits Float16.to_bits 0x7c03 0xff15;
  check_boxing Bfloat16.of_bits Bfloat16.to_bits 0x7f83 0xffde;
  check_rounding
    (fun bits -> Float16.to_float (Float16.of_bits bits))
    (fun f -> Float16.to_bits (Float16.of_float f))
    0x7c00 65520.;
  check_rounding
    (fun bits -> Bfloat16.to_float (Bfloat16.of_bits bits))
    (fun f -> Bfloat16.to_bits (Bfloat16.of_float f))
    0x7f80 0x1.ffp127;
  assert (Float16.to_bits Float16.one = 0x3c00);
  assert (Bfloat16.to_bits Bfloat16.one = 0x3f80);
  assert (Bfloat16.is_nan (Bfloat16.of_float32 (Float32.of_bits 0x7f800001l)));
  let record = { data = H.of_bits 0x3c00 } in
  record.data <- H.add record.data record.data;
  assert (H.to_bits record.data = 0x4000);
  let b = B.of_bfloat16 (Bfloat16.of_float 1.5) in
  assert (B.to_bits (B.mul b b) = 0x4010);
  let a = [| H.of_bits 0x7c01; H.of_bits 0x8000; H.of_bits 0xffff |] in
  assert (H.Array.length a = 3);
  assert (H.to_bits (H.Array.get a 2) = 0xffff);
  expect_bounds (fun () -> H.Array.set a 3 (H.of_bits 0));
  expect_bounds (fun () -> ignore (H.to_bits (H.Array.get a (-1))));
  for n = 0 to 33 do
    let b = B.Array.make n (B.of_bits 0xfff1) in
    assert (B.Array.length b = n);
    for i = 0 to n - 1 do
      assert (B.to_bits (B.Array.get b i) = 0xfff1)
    done
  done;
  if Sys.backend_type = Sys.Native then (
    (* Four values per word, rounded up. *)
    let a = H.Array.make 17 (H.of_bits 0) in
    assert (Obj.size (Obj.repr a) = 5))
