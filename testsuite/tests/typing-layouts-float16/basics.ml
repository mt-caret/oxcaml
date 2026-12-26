(* TEST
 flambda2;
 flags = "-extension small_numbers";
 expect;
*)

(* The two distinct numeric types have a common layout. *)
let pass (type a : float16) (x : a) = x
let half (x : float16_u) = pass x
let bf (x : bfloat16_u) = pass x
[%%expect{|
val pass : ('a : float16). 'a -> 'a = <fun>
val half : float16_u -> float16_u = <fun>
val bf : bfloat16_u -> bfloat16_u = <fun>
|}];;

let bad (x : float16_u) : bfloat16_u = x
[%%expect{|
Line 1, characters 39-40:
1 | let bad (x : float16_u) : bfloat16_u = x
                                           ^
Error: The value "x" has type "float16_u" but an expression was expected of type
         "bfloat16_u"
|}];;

let bad (x : float16) : bfloat16 = x
[%%expect{|
Line 1, characters 35-36:
1 | let bad (x : float16) : bfloat16 = x
                                       ^
Error: The value "x" has type "float16" but an expression was expected of type
         "bfloat16"
|}];;

let bad (x : int16#) = pass x
[%%expect{|
Line 1, characters 28-29:
1 | let bad (x : int16#) = pass x
                                ^
Error: The value "x" has type "int16#" but an expression was expected of type
         "('a : float16)"
       The layout of int16# is bits16
         because it is the unboxed version of the primitive type int16.
       But the layout of int16# must be a sublayout of float16
         because of the definition of pass at line 1, characters 9-39.
|}];;

let bad (x : float32_u) = pass x
[%%expect{|
Line 1, characters 31-32:
1 | let bad (x : float32_u) = pass x
                                   ^
Error: The value "x" has type "float32_u" but an expression was expected of type
         "('a : float16)"
       The layout of float32_u is float32
         because it is the primitive type float32_u.
       But the layout of float32_u must be a sublayout of float16
         because of the definition of pass at line 1, characters 9-39.
|}];;

let v8 (x : bfloat16x8#) = x
let v16 (x : bfloat16x16#) = x
let v32 (x : bfloat16x32#) = x
[%%expect{|
val v8 : bfloat16x8# -> bfloat16x8# = <fun>
val v16 : bfloat16x16# -> bfloat16x16# = <fun>
val v32 : bfloat16x32# -> bfloat16x32# = <fun>
|}];;

let bad (x : bfloat16x8#) : float16x8# = x
[%%expect{|
Line 1, characters 41-42:
1 | let bad (x : bfloat16x8#) : float16x8# = x
                                             ^
Error: The value "x" has type "bfloat16x8#"
       but an expression was expected of type "float16x8#"
|}];;
