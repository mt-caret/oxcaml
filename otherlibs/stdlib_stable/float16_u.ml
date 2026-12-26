include Float16_common.Binary16.Unboxed

let of_float16 = of_boxed
let to_float16 = to_boxed

module Array = struct
  include Array

  external narrow :
    float32_u array -> int -> t array -> int -> int -> unit @@ portable
    = "caml_simd_bytecode_not_supported" "caml_float16_blit_of_float32"
    [@@noalloc]

  let blit_from_float32 ~src ~src_pos ~dst ~dst_pos ~len =
    let open Float16_common in
    let name = "blit_from_float32" in
    check_range name (Float32_array.length src) src_pos len;
    check_range name (length dst) dst_pos len;
    match Sys.backend_type with
    | Native -> blit_chunks narrow src src_pos dst dst_pos len
    | Bytecode | Other _ ->
      for i = 0 to len - 1 do
        set dst (dst_pos + i) (of_float32 (Float32_array.get src (src_pos + i)))
      done
end
