open Stdlib_stable

external has_half : unit -> bool = "has_check_float16"

external has_bf : unit -> bool = "has_check_bfloat16"

external check_half :
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u ->
  float16_u = "unused" "check_float16"
[@@noalloc]

external check_bf :
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u ->
  bfloat16_u = "unused" "check_bfloat16"
[@@noalloc]

let () =
  (if has_half ()
   then
     let h n = Float16_u.of_bits (0xfc01 + n) in
     let result =
       check_half (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7) (h 8) (h 9)
     in
     assert (Float16_u.to_bits result = 0xfc0a));
  if has_bf ()
  then
    let b n = Bfloat16_u.of_bits (0xff81 + n) in
    let result =
      check_bf (b 0) (b 1) (b 2) (b 3) (b 4) (b 5) (b 6) (b 7) (b 8) (b 9)
    in
    assert (Bfloat16_u.to_bits result = 0xff8a)
