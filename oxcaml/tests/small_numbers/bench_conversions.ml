(* Native x86-64 conversion microbenchmark. Pass one kernel name and
   an element count. To compare against a compiler predating the SIMD
   APIs, compile just the scalar section ending at the marker below. *)
open Stdlib_stable
module H = Float16_u
module B = Bfloat16_u

external make32 : int -> float32_u -> float32_u array = "%makearray_dynamic"
external get32 : float32_u array -> int -> float32_u = "%array_safe_get"
external set32 : float32_u array -> int -> float32_u -> unit = "%array_safe_set"

let kernel = Sys.argv.(1)
let n = int_of_string Sys.argv.(2)
let () =
  if n <= 0 || n mod 8 <> 0 then invalid_arg "expected a positive multiple of 8"

let h = H.Array.make n (H.of_bits 0)
let b = B.Array.make n (B.of_bits 0)
let f = make32 n (Float32_u.of_float32 Float32.zero)
let () =
  (* Deterministic finite inputs with varied signs, exponents and mantissas. *)
  for i = 0 to n - 1 do
    let r = (i * 1664525 + 1013904223) land 0xffff_ffff in
    let x = (r land 0x83ff_ffff) lor 0x3c00_0000 in
    let y = Float32_u.of_float32 (Float32.of_bits (Int32.of_int x)) in
    H.Array.set h i (H.of_float32 y);
    B.Array.set b i (B.of_float32 y);
    set32 f i y
  done

let checksum narrow =
  let acc = ref 0 in
  for i = 0 to n - 1 do
    let v =
      if narrow then H.to_bits (H.Array.get h i)
      else Int32.to_int (Float32.to_bits (Float32_u.to_float32 (get32 f i)))
    in
    acc := (!acc * 65599) lxor v
  done;
  !acc

let run name op =
  if kernel = name then (
    Gc.full_major ();
    let batch reps =
      let t = Unix.gettimeofday () in
      for _ = 1 to reps do op () done;
      Unix.gettimeofday () -. t
    in
    let rec calibrate reps =
      if batch reps >= 0.015 then reps else calibrate (2 * reps)
    in
    let reps = calibrate 1 in
    let samples = Array.init 11 (fun _ ->
      batch reps *. 1e9 /. float_of_int (n * reps))
    in
    let hash = checksum (String.ends_with ~suffix:"narrow" name) in
    Array.iteri (fun i ns ->
      Printf.printf "%s,%d,%d,%d,%.6f,%d\n" name n reps i ns hash) samples;
    exit 0)

let () =
  run "scalar-half" (fun () ->
    for i = 0 to n - 1 do
      set32 f i (H.to_float32 (H.Array.get h i))
    done);
  run "scalar-narrow" (fun () ->
    for i = 0 to n - 1 do
      H.Array.set h i (H.of_float32 (get32 f i))
    done);
  run "scalar-bf" (fun () ->
    for i = 0 to n - 1 do
      set32 f i (B.to_float32 (B.Array.get b i))
    done)

(* End of scalar section. *)
external load8 : float32_u array -> int -> float32x8#
  = "%caml_unboxed_float32_array_get256#"
external store8 : float32_u array -> int -> float32x8# -> unit
  = "%caml_unboxed_float32_array_set256#"

let () =
  run "simd-half" (fun () ->
    for k = 0 to n / 8 - 1 do
      let i = 8 * k in
      store8 f i (Float16x8.to_float32x8 (Float16x8.load h i))
    done);
  run "simd-narrow" (fun () ->
    for k = 0 to n / 8 - 1 do
      let i = 8 * k in
      Float16x8.store h i (Float16x8.of_float32x8 (load8 f i))
    done);
  run "simd-bf" (fun () ->
    for k = 0 to n / 8 - 1 do
      let i = 8 * k in
      store8 f i (Bfloat16x8.to_float32x8 (Bfloat16x8.load b i))
    done);
  run "bulk-half" (fun () ->
    H.Array.blit_to_float32 ~src:h ~src_pos:0 ~dst:f ~dst_pos:0 ~len:n);
  run "bulk-narrow" (fun () ->
    H.Array.blit_from_float32 ~src:f ~src_pos:0 ~dst:h ~dst_pos:0 ~len:n);
  run "bulk-bf" (fun () ->
    B.Array.blit_to_float32 ~src:b ~src_pos:0 ~dst:f ~dst_pos:0 ~len:n);
  invalid_arg "expected {scalar,simd,bulk}-{half,narrow,bf}"
