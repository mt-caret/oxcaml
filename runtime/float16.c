/* Boxed binary16 and bfloat16 values. The representation is always a raw
   16-bit word, including for signalling NaNs. */
#define CAML_INTERNALS
#include "caml/alloc.h"
#include "caml/bigarray.h"
#include "caml/custom.h"
#include "caml/intext.h"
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
