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

external make32 : int -> float32_u -> float32_u array = "%makearray_dynamic"
external get32 : float32_u array -> int -> float32_u = "%array_safe_get"
external set32 : float32_u array -> int -> float32_u -> unit = "%array_safe_set"

let bits32 x = Float32.to_bits (Float32_u.to_float32 x)
let of_bits32 x = Float32_u.of_float32 (Float32.of_bits x)

(* Cross a chunk boundary, use unaligned offsets and cover every encoding. *)
let () =
  let len = 65539 in
  let h = H.Array.make (len + 1) (H.of_bits 0) in
  let b = B.Array.make (len + 1) (B.of_bits 0) in
  let f = make32 (len + 4) (of_bits32 1l) in
  for i = 0 to len - 1 do
    H.Array.set h (i + 1) (H.of_bits i);
    B.Array.set b (i + 1) (B.of_bits i)
  done;
  B.Array.blit_to_float32 ~src:b ~src_pos:1 ~dst:f ~dst_pos:3 ~len;
  for i = 0 to len - 1 do
    let expected = Int32.shift_left (Int32.of_int i) 16 in
    assert (bits32 (get32 f (i + 3)) = expected)
  done;
  H.Array.blit_to_float32 ~src:h ~src_pos:1 ~dst:f ~dst_pos:3 ~len;
  assert (bits32 (get32 f 2) = 1l);
  assert (bits32 (get32 f (len + 3)) = 1l);
  H.Array.blit_from_float32 ~src:f ~src_pos:3 ~dst:h ~dst_pos:1 ~len;
  for i = 0 to len - 1 do
    let x = Float16.of_bits (i land 0xffff) in
    let y = Float32_u.to_float32 (get32 f (i + 3)) in
    let z = H.Array.get h (i + 1) in
    if Float16.is_nan x then (
      assert (Float32.is_nan y);
      assert (H.is_nan z))
    else (
      let expected = Float32.of_float (Float16.to_float x) in
      assert (Float32.to_bits y = Float32.to_bits expected);
      assert (H.to_bits z = i land 0xffff))
  done

let () =
  let h = H.Array.make 18 (H.of_bits 0) in
  let f = make32 18 (of_bits32 0l) in
  let inputs =
    [| 0x33000000l; 0x33000001l; 0x387fe000l; 0x3f800fffl; 0x3f801000l;
       0x3f801001l; 0x3f803000l; 0x477fefffl; 0x477ff000l; 0xbf801000l;
       0x80000000l; 0x7f800000l; 0x7f800001l |]
  in
  for i = 0 to 17 do
    set32 f i (of_bits32 inputs.(i mod Array.length inputs))
  done;
  let blit = H.Array.blit_from_float32 ~src:f ~dst:h in
  for len = 0 to 17 do
    H.Array.set h len (H.of_bits 0x1234);
    blit ~src_pos:0 ~dst_pos:0 ~len;
    assert (H.to_bits (H.Array.get h len) = 0x1234);
    for i = 0 to len - 1 do
      let x = get32 f i in
      let ref_bits =
        Float16.to_bits (Float16.of_float
          (Float32.to_float (Float32_u.to_float32 x)))
      in
      let check h =
        if ref_bits land 0x7fff > 0x7c00 then assert (H.is_nan h)
        else assert (H.to_bits h = ref_bits)
      in
      check (H.of_float32 x);
      check (H.Array.get h i)
    done
  done;
  blit ~src_pos:18 ~dst_pos:18 ~len:0;
  H.Array.set h 0 (H.of_bits 42);
  expect_bounds (fun () -> blit ~src_pos:1 ~dst_pos:0 ~len:18);
  expect_bounds (fun () -> blit ~src_pos:0 ~dst_pos:(-1) ~len:1);
  expect_bounds (fun () -> blit ~src_pos:0 ~dst_pos:0 ~len:(-1));
  expect_bounds (fun () -> blit ~src_pos:max_int ~dst_pos:0 ~len:1);
  assert (H.to_bits (H.Array.get h 0) = 42);
  expect_bounds (fun () ->
    H.Array.blit_to_float32 ~src:h ~src_pos:0 ~dst:f ~dst_pos:1 ~len:max_int)
