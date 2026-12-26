/* Boxed binary16 and bfloat16 values. The representation is always a raw
   16-bit word, including for signalling NaNs. */
#define CAML_INTERNALS
#if defined(__x86_64__)
#include <immintrin.h>
#elif defined(__aarch64__)
#include <arm_neon.h>
#endif
#include "caml/alloc.h"
#include "caml/bigarray.h"
#include "caml/cpu.h"
#include "caml/custom.h"
#include "caml/intext.h"
#include "caml/float32.h"
#include "caml/memory.h"
#include "caml/mlvalues.h"

#define Float16_bits(v) (*((uint16_t *)Data_custom_val(v)))

/* Both encodings use sign-magnitude with monotonically increasing positive
   magnitudes. Keep comparisons and hashing independent of the host FP mode. */
static int float16_key(value v)
{
  uint16_t bits = Float16_bits(v);
  int mag = bits & 0x7fff;
  int inf = Custom_ops_val(v) == &caml_float16_ops ? 0x7c00 : 0x7f80;
  if (mag > inf) return -0x8000; /* All NaNs precede negative infinity. */
  return bits & 0x8000 ? -mag : mag;
}

static int float16_cmp(value a, value b)
{
  int x = float16_key(a), y = float16_key(b);
  if (x == -0x8000 || y == -0x8000) Caml_state->compare_unordered = 1;
  return (x > y) - (x < y);
}

static intnat float16_hash(value v)
{
  return float16_key(v);
}

static uintnat float16_deserialize(void *dst)
{
  *((uint16_t *)dst) = caml_deserialize_uint_2();
  return 2;
}

static void float16_serialize(value v, uintnat *size32, uintnat *size64)
{
  caml_serialize_int_2(Float16_bits(v));
  *size32 = *size64 = 2;
}

static const struct custom_fixed_length float16_length = {2, 2};

CAMLexport const struct custom_operations caml_float16_ops = {
  "_f16", custom_finalize_default, float16_cmp, float16_hash,
  float16_serialize, float16_deserialize, custom_compare_ext_default,
  &float16_length
};

CAMLexport const struct custom_operations caml_bfloat16_ops = {
  "_bf16", custom_finalize_default, float16_cmp, float16_hash,
  float16_serialize, float16_deserialize, custom_compare_ext_default,
  &float16_length
};

CAMLprim value caml_float16_of_bits(value bits)
{
  value v = caml_alloc_custom(&caml_float16_ops, 2, 0, 1);
  Float16_bits(v) = Long_val(bits);
  return v;
}

CAMLprim value caml_bfloat16_of_bits(value bits)
{
  value v = caml_alloc_custom(&caml_bfloat16_ops, 2, 0, 1);
  Float16_bits(v) = Long_val(bits);
  return v;
}

CAMLprim value caml_float16_to_bits(value v)
{
  return Val_long(Float16_bits(v));
}

CAMLprim value caml_float16_of_double_bytecode(value v)
{
  return Val_long(caml_float16_of_double(Double_val(v)));
}

CAMLprim value caml_double_of_float16_bytecode(value v)
{
  return caml_copy_double(caml_double_of_float16(Long_val(v)));
}

/* Scalar fallback for targets without hardware conversion builtins. */
CAMLexport float caml_float32_of_float16_bits(intnat bits)
{
#ifdef __aarch64__
  return (float)vget_lane_f16(vreinterpret_f16_u16(vdup_n_u16(bits)), 0);
#else
  return (float)caml_double_of_float16(bits);
#endif
}

CAMLexport intnat caml_float16_bits_of_float32(float x)
{
#ifdef __aarch64__
  return vget_lane_u16(vreinterpret_u16_f16(vdup_n_f16((float16_t)x)), 0);
#else
  return caml_float16_of_double((double)x);
#endif
}

CAMLprim value caml_float32_of_float16_bits_bytecode(value v)
{
  return caml_copy_float32(caml_float32_of_float16_bits(Long_val(v)));
}

CAMLprim value caml_float16_bits_of_float32_bytecode(value v)
{
  return Val_long(caml_float16_bits_of_float32(Float32_val(v)));
}

/* Round once from binary64, including at subnormal and overflow boundaries.
   First rounding to binary32 would lose which side of a midpoint x lies on. */
CAMLexport intnat caml_bfloat16_of_double(double x)
{
  union { double d; uint64_t u; } bits = { .d = x };
  uint16_t sign = (bits.u >> 48) & 0x8000;
  int exp = ((bits.u >> 52) & 0x7ff) - 1023;
  uint64_t hidden = UINT64_C(1) << 52;
  uint64_t frac = bits.u & (hidden - 1);
  if (exp == 1024 && frac != 0) return sign | 0x7fc0 | (frac >> 45);
  if (exp > 127) return sign | 0x7f80;
  if (exp < -134) return sign;
  int shift = 45 + (exp < -126 ? -126 - exp : 0);
  uint64_t significand = hidden | frac;
  uint64_t halfway = UINT64_C(1) << (shift - 1);
  unsigned high = significand >> shift;
  unsigned rounded = (significand + halfway - 1 + (high & 1)) >> shift;
  /* The hidden bit contributes one to the biased exponent. */
  return sign | ((exp < -126 ? 0 : (exp + 126) << 7) + rounded);
}

CAMLprim value caml_bfloat16_of_double_bytecode(value v)
{
  return Val_long(caml_bfloat16_of_double(Double_val(v)));
}

/* Native fallbacks for the vector builtins. The 256-bit calling convention
   on x86 requires AVX even if the target has no F16C or AVX2. */
typedef uint16_t half8 __attribute__((vector_size(16)));
typedef float single4 __attribute__((vector_size(16)));
typedef float single8 __attribute__((vector_size(32)));

#ifdef __x86_64__
#define VEC256_ABI __attribute__((target("avx")))
#else
#define VEC256_ABI
#endif

static inline float widen_bfloat16(uint16_t bits)
{
  union { uint32_t u; float f; } x = { .u = (uint32_t)bits << 16 };
  return x.f;
}

CAMLexport single4 caml_bfloat16x8_to_float32x4_low(half8 x)
{
  single4 r;
  for (int i = 0; i < 4; i++) r[i] = widen_bfloat16(x[i]);
  return r;
}

CAMLexport single4 caml_bfloat16x8_to_float32x4_high(half8 x)
{
  single4 r;
  for (int i = 0; i < 4; i++) r[i] = widen_bfloat16(x[i + 4]);
  return r;
}

CAMLexport VEC256_ABI single8 caml_bfloat16x8_to_float32x8(half8 x)
{
  single8 r;
  for (int i = 0; i < 8; i++) r[i] = widen_bfloat16(x[i]);
  return r;
}

CAMLexport VEC256_ABI single8 caml_float16x8_to_float32x8(half8 x)
{
  single8 r;
  for (int i = 0; i < 8; i++) r[i] = caml_float32_of_float16_bits(x[i]);
  return r;
}

CAMLexport VEC256_ABI half8 caml_float16x8_of_float32x8(single8 x)
{
  half8 r;
  for (int i = 0; i < 8; i++) r[i] = caml_float16_bits_of_float32(x[i]);
  return r;
}

#ifdef __x86_64__
/* Keep ISA-specific loops in separate functions. Baseline programs may
   load this runtime on machines without AVX. */
__attribute__((target("avx,f16c")))
static void widen_f16c(const uint16_t *src, float *dst, intnat len)
{
  intnat i = 0;
  for (; i + 8 <= len; i += 8) {
    __m128i h = _mm_loadu_si128((const __m128i *)(src + i));
    _mm256_storeu_ps(dst + i, _mm256_cvtph_ps(h));
  }
  for (; i < len; i++) dst[i] = _cvtsh_ss(src[i]);
}

__attribute__((target("avx,f16c")))
static void narrow_f16c(const float *src, uint16_t *dst, intnat len)
{
  intnat i = 0;
  for (; i + 8 <= len; i += 8) {
    __m256 f = _mm256_loadu_ps(src + i);
    _mm_storeu_si128((__m128i *)(dst + i),
                     _mm256_cvtps_ph(f, _MM_FROUND_TO_NEAREST_INT));
  }
  for (; i < len; i++) dst[i] = _cvtss_sh(src[i], _MM_FROUND_TO_NEAREST_INT);
}

__attribute__((target("avx2")))
static void widen_bf16_avx2(const uint16_t *src, float *dst, intnat len)
{
  intnat i = 0;
  for (; i + 8 <= len; i += 8) {
    __m128i h = _mm_loadu_si128((const __m128i *)(src + i));
    __m256i bits = _mm256_slli_epi32(_mm256_cvtepu16_epi32(h), 16);
    _mm256_storeu_ps(dst + i, _mm256_castsi256_ps(bits));
  }
  for (; i < len; i++) dst[i] = widen_bfloat16(src[i]);
}
#endif

/* The OCaml wrappers check both ranges. Only native arrays have packed
   payloads. The bytecode wrappers use ordinary array operations instead. */
CAMLexport value caml_float16_blit_to_float32(value a, value ofs,
                                             value b, value pos, value n)
{
  atomic_thread_fence(memory_order_acquire);
  const uint16_t *src = (const uint16_t *)a + Long_val(ofs);
  float *dst = (float *)b + Long_val(pos);
  intnat len = Long_val(n);
#ifdef __x86_64__
  if (caml_cpu_f16c) {
    widen_f16c(src, dst, len);
    return Val_unit;
  }
#endif
  intnat i = 0;
#ifdef __aarch64__
  for (; i + 4 <= len; i += 4) {
    float16x4_t h = vreinterpret_f16_u16(vld1_u16(src + i));
    vst1q_f32(dst + i, vcvt_f32_f16(h));
  }
#endif
  for (; i < len; i++) dst[i] = caml_float32_of_float16_bits(src[i]);
  return Val_unit;
}

CAMLexport value caml_float16_blit_of_float32(value a, value ofs,
                                             value b, value pos, value n)
{
  atomic_thread_fence(memory_order_acquire);
  const float *src = (const float *)a + Long_val(ofs);
  uint16_t *dst = (uint16_t *)b + Long_val(pos);
  intnat len = Long_val(n);
#ifdef __x86_64__
  if (caml_cpu_f16c) {
    narrow_f16c(src, dst, len);
    return Val_unit;
  }
#endif
  intnat i = 0;
#ifdef __aarch64__
  for (; i + 4 <= len; i += 4) {
    float16x4_t h = vcvt_f16_f32(vld1q_f32(src + i));
    vst1_u16(dst + i, vreinterpret_u16_f16(h));
  }
#endif
  for (; i < len; i++) dst[i] = caml_float16_bits_of_float32(src[i]);
  return Val_unit;
}

CAMLexport value caml_bfloat16_blit_to_float32(value a, value ofs,
                                              value b, value pos, value n)
{
  atomic_thread_fence(memory_order_acquire);
  const uint16_t *src = (const uint16_t *)a + Long_val(ofs);
  float *dst = (float *)b + Long_val(pos);
  intnat len = Long_val(n);
#ifdef __x86_64__
  if (__builtin_cpu_supports("avx2")) {
    widen_bf16_avx2(src, dst, len);
    return Val_unit;
  }
#endif
  intnat i = 0;
#ifdef __aarch64__
  for (; i + 4 <= len; i += 4) {
    uint32x4_t bits = vshll_n_u16(vld1_u16(src + i), 16);
    vst1q_f32(dst + i, vreinterpretq_f32_u32(bits));
  }
#endif
  for (; i < len; i++) dst[i] = widen_bfloat16(src[i]);
  return Val_unit;
}
