#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <exception>
#include <new>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "mlx/array.h"
#include "mlx/device.h"
#include "mlx/fast.h"
#include "mlx/io.h"
#include "mlx/ops.h"

namespace mx = mlx::core;

static void mlx_finalize(value v) {
  auto* a = reinterpret_cast< mx::array* >(Data_custom_val(v));
  a->~array();
}

static struct custom_operations mlx_array_ops = {
  "mlx-native.array.1",
  mlx_finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default,
};

static mx::array& mlx_unwrap(value v) {
  return *reinterpret_cast< mx::array* >(Data_custom_val(v));
}

static value mlx_wrap(mx::array a) {
  size_t nbytes = a.size() * mx::size_of(a.dtype());
  value v = caml_alloc_custom_mem(&mlx_array_ops, sizeof(mx::array), nbytes);
  new (Data_custom_val(v)) mx::array(std::move(a));
  return v;
}

#define MLX_CATCH_ALL \
  catch (const std::exception& e) { caml_failwith(e.what()); } \
  catch (...) { caml_failwith("mlx: unknown C++ exception"); }

static std::vector< int > mlx_int_list(value l) {
  std::vector< int > v;
  for (; l != Val_int(0); l = Field(l, 1)) v.push_back(Int_val(Field(l, 0)));
  return v;
}

static mx::Shape mlx_shape(value l) {
  mx::Shape s;
  for (; l != Val_int(0); l = Field(l, 1)) s.push_back(Int_val(Field(l, 0)));
  return s;
}

static int mlx_dtype_to_int(const mx::Dtype& t) {
  if (t == mx::float32) return 0;
  if (t == mx::float16) return 1;
  if (t == mx::bfloat16) return 2;
  if (t == mx::float64) return 3;
  if (t == mx::int32) return 4;
  if (t == mx::int64) return 5;
  if (t == mx::uint32) return 6;
  if (t == mx::bool_) return 7;
  return -1;
}

static mx::Dtype mlx_dtype_of_int(int t) {
  switch (t) {
    case 0: return mx::float32;
    case 1: return mx::float16;
    case 2: return mx::bfloat16;
    case 3: return mx::float64;
    case 4: return mx::int32;
    case 5: return mx::int64;
    case 6: return mx::uint32;
    case 7: return mx::bool_;
    default: caml_failwith("mlx: bad dtype tag");
  }
}

extern "C" {

CAMLprim value mlxh_gpu_available(value unit) {
  CAMLparam1(unit);
  CAMLreturn(
    Val_bool(mx::device_count(mx::Device::DeviceType::gpu) > 0));
}

CAMLprim value mlxh_set_default_gpu(value unit) {
  CAMLparam1(unit);
  try {
    mx::set_default_device(mx::Device(mx::Device::DeviceType::gpu, 0));
  }
  MLX_CATCH_ALL
  CAMLreturn(Val_unit);
}

CAMLprim value mlxh_shape(value v) {
  CAMLparam1(v);
  CAMLlocal2(res, cons);
  try {
    res = Val_int(0);
    const auto& s = mlx_unwrap(v).shape();
    for (auto it = s.rbegin(); it != s.rend(); ++it) {
      cons = caml_alloc(2, 0);
      Store_field(cons, 0, Val_int(*it));
      Store_field(cons, 1, res);
      res = cons;
    }
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_ndim(value v) {
  CAMLparam1(v);
  CAMLreturn(Val_int(mlx_unwrap(v).ndim()));
}

CAMLprim value mlxh_size(value v) {
  CAMLparam1(v);
  CAMLreturn(Val_long(mlx_unwrap(v).size()));
}

CAMLprim value mlxh_dtype(value v) {
  CAMLparam1(v);
  CAMLreturn(Val_int(mlx_dtype_to_int(mlx_unwrap(v).dtype())));
}

CAMLprim value mlxh_eval(value v) {
  CAMLparam1(v);
  try {
    mlx_unwrap(v).eval();
  }
  MLX_CATCH_ALL
  CAMLreturn(Val_unit);
}

CAMLprim value mlxh_to_float_array(value v) {
  CAMLparam1(v);
  CAMLlocal1(res);
  try {
    auto& a = mlx_unwrap(v);
    mx::array f = (a.dtype() == mx::float32) ? a : mx::astype(a, mx::float32);
    f.eval();
    size_t n = f.size();
    const float* p = f.data< float >();
    res = caml_alloc_float_array((mlsize_t)n);
    for (size_t i = 0; i < n; ++i) {
      Store_double_flat_field(res, (mlsize_t)i, (double)p[i]);
    }
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_from_float_array(value data, value shape, value dtype_tag) {
  CAMLparam3(data, shape, dtype_tag);
  CAMLlocal1(res);
  try {
    std::vector< double > v;
    v.reserve(caml_array_length(data));
    for (mlsize_t i = 0; i < caml_array_length(data); ++i) {
      v.push_back(Double_flat_field(data, i));
    }

    res = mlx_wrap(mx::array(
      v.begin(),
      mlx_shape(shape),
      mlx_dtype_of_int(Int_val(dtype_tag))));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_from_int_array(value data, value shape, value dtype_tag) {
  CAMLparam3(data, shape, dtype_tag);
  CAMLlocal1(res);
  try {
    std::vector< int64_t > v;
    v.reserve(caml_array_length(data));
    for (mlsize_t i = 0; i < caml_array_length(data); ++i) {
      v.push_back(Long_val(Field(data, i)));
    }
    res = mlx_wrap(mx::array(
      v.begin(),
      mlx_shape(shape),
      mlx_dtype_of_int(Int_val(dtype_tag))));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_arange(value start, value stop, value step, value dtype_tag) {
  CAMLparam4(start, stop, step, dtype_tag);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::arange(
      Double_val(start),
      Double_val(stop),
      Double_val(step),
      mlx_dtype_of_int(Int_val(dtype_tag))));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

#define MLX_BINOP(NAME, EXPR) \
  CAMLprim value NAME(value x, value y) { \
    CAMLparam2(x, y); \
    CAMLlocal1(res); \
    try { res = mlx_wrap(EXPR); } \
    MLX_CATCH_ALL \
    CAMLreturn(res); \
  }

MLX_BINOP(mlxh_add, mx::add(mlx_unwrap(x), mlx_unwrap(y)))
MLX_BINOP(mlxh_sub, mx::subtract(mlx_unwrap(x), mlx_unwrap(y)))
MLX_BINOP(mlxh_mul, mx::multiply(mlx_unwrap(x), mlx_unwrap(y)))
MLX_BINOP(mlxh_div, mx::divide(mlx_unwrap(x), mlx_unwrap(y)))
MLX_BINOP(mlxh_matmul, mx::matmul(mlx_unwrap(x), mlx_unwrap(y)))

#define MLX_UNOP(NAME, EXPR) \
  CAMLprim value NAME(value x) { \
    CAMLparam1(x); \
    CAMLlocal1(res); \
    try { res = mlx_wrap(EXPR); } \
    MLX_CATCH_ALL \
    CAMLreturn(res); \
  }

MLX_UNOP(mlxh_neg, -mlx_unwrap(x))
MLX_UNOP(mlxh_sigmoid, mx::sigmoid(mlx_unwrap(x)))
MLX_UNOP(mlxh_exp, mx::exp(mlx_unwrap(x)))
MLX_UNOP(mlxh_sqrt, mx::sqrt(mlx_unwrap(x)))
MLX_UNOP(mlxh_rsqrt, mx::rsqrt(mlx_unwrap(x)))
MLX_UNOP(mlxh_square, mx::square(mlx_unwrap(x)))
MLX_UNOP(mlxh_sin, mx::sin(mlx_unwrap(x)))
MLX_UNOP(mlxh_cos, mx::cos(mlx_unwrap(x)))
MLX_UNOP(mlxh_transpose, mx::transpose(mlx_unwrap(x)))
MLX_UNOP(mlxh_matrix_transpose, mx::matrix_transpose(mlx_unwrap(x)))

CAMLprim value mlxh_transpose_axes(value x, value axes) {
  CAMLparam2(x, axes);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::transpose(mlx_unwrap(x), mlx_int_list(axes)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_reshape(value x, value shape) {
  CAMLparam2(x, shape);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::reshape(mlx_unwrap(x), mlx_shape(shape)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_expand_dims(value x, value axis) {
  CAMLparam2(x, axis);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::expand_dims(mlx_unwrap(x), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_squeeze(value x, value axis) {
  CAMLparam2(x, axis);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::squeeze(mlx_unwrap(x), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_take_int(value x, value index, value axis) {
  CAMLparam3(x, index, axis);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::take(mlx_unwrap(x), Int_val(index), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_take_array(value x, value indices, value axis) {
  CAMLparam3(x, indices, axis);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(
      mx::take(mlx_unwrap(x), mlx_unwrap(indices), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_concatenate(value list, value axis) {
  CAMLparam2(list, axis);
  CAMLlocal1(res);
  try {
    std::vector< mx::array > vs;
    for (value l = list; l != Val_int(0); l = Field(l, 1)) {
      vs.push_back(mlx_unwrap(Field(l, 0)));
    }
    res = mlx_wrap(mx::concatenate(std::move(vs), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_stack(value list, value axis) {
  CAMLparam2(list, axis);
  CAMLlocal1(res);
  try {
    std::vector< mx::array > vs;
    for (value l = list; l != Val_int(0); l = Field(l, 1)) {
      vs.push_back(mlx_unwrap(Field(l, 0)));
    }
    res = mlx_wrap(mx::stack(std::move(vs), Int_val(axis)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_astype(value x, value dtype_tag) {
  CAMLparam2(x, dtype_tag);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::astype(mlx_unwrap(x), mlx_dtype_of_int(Int_val(dtype_tag))));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

#define MLX_REDUCE(NAME, EXPR_ALL, EXPR_AXES) \
  CAMLprim value NAME(value x, value axes, value keepdims) { \
    CAMLparam3(x, axes, keepdims); \
    CAMLlocal1(res); \
    try { \
      if (axes == Val_int(0)) { \
        res = mlx_wrap(EXPR_ALL); \
      } else { \
        res = mlx_wrap(EXPR_AXES); \
      } \
    } \
    MLX_CATCH_ALL \
    CAMLreturn(res); \
  }

MLX_REDUCE(
  mlxh_sum,
  mx::sum(mlx_unwrap(x), Bool_val(keepdims)),
  mx::sum(mlx_unwrap(x), mlx_int_list(axes), Bool_val(keepdims)))
MLX_REDUCE(
  mlxh_mean,
  mx::mean(mlx_unwrap(x), Bool_val(keepdims)),
  mx::mean(mlx_unwrap(x), mlx_int_list(axes), Bool_val(keepdims)))
MLX_REDUCE(
  mlxh_max,
  mx::max(mlx_unwrap(x), Bool_val(keepdims)),
  mx::max(mlx_unwrap(x), mlx_int_list(axes), Bool_val(keepdims)))

CAMLprim value mlxh_softmax(value x, value axes, value precise) {
  CAMLparam3(x, axes, precise);
  CAMLlocal1(res);
  try {
    if (axes == Val_int(0)) {
      res = mlx_wrap(mx::softmax(mlx_unwrap(x), Bool_val(precise)));
    } else {
      res = mlx_wrap(
        mx::softmax(mlx_unwrap(x), mlx_int_list(axes), Bool_val(precise)));
    }
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_fast_rms_norm(value x, value w, value eps) {
  CAMLparam3(x, w, eps);
  CAMLlocal1(res);
  try {
    std::optional< mx::array > wo;
    if (Is_block(w)) wo = mlx_unwrap(Field(w, 0));
    res = mlx_wrap(mx::fast::rms_norm(mlx_unwrap(x), wo, (float)Double_val(eps)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

static value mlxh_fast_rope_impl(
  value x, value dims, value traditional, value base, value scale, value offset) {
  CAMLparam3(x, traditional, scale);
  CAMLlocal1(res);
  try {
    double b = Double_val(base);
    res = mlx_wrap(mx::fast::rope(
      mlx_unwrap(x),
      Int_val(dims),
      Bool_val(traditional),
      (b > 0.0) ? std::optional< float >((float)b) : std::nullopt,
      (float)Double_val(scale),
      Int_val(offset)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_fast_rope(
  value* argv, int argn) {
  return mlxh_fast_rope_impl(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

CAMLprim value mlxh_fast_rope_native(
  value x, value dims, value traditional, value base, value scale, value offset) {
  return mlxh_fast_rope_impl(x, dims, traditional, base, scale, offset);
}

static value mlxh_fast_sdpa_impl(
  value q, value k, value v, value scale, value mode, value mask) {
  CAMLparam3(q, k, v);
  CAMLlocal1(res);
  try {
    std::optional< mx::array > mo;
    if (Is_block(mask)) mo = mlx_unwrap(Field(mask, 0));
    res = mlx_wrap(mx::fast::scaled_dot_product_attention(
      mlx_unwrap(q),
      mlx_unwrap(k),
      mlx_unwrap(v),
      (float)Double_val(scale),
      -1,
      std::string(String_val(mode)),
      mo));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_fast_sdpa(
  value* argv, int argn) {
  return mlxh_fast_sdpa_impl(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

CAMLprim value mlxh_fast_sdpa_native(
  value q, value k, value v, value scale, value mode, value mask) {
  return mlxh_fast_sdpa_impl(q, k, v, scale, mode, mask);
}

static value mlxh_quantized_matmul_impl(
  value x,
  value w,
  value scales,
  value biases,
  value group_size,
  value bits) {
  CAMLparam3(x, group_size, bits);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::quantized_matmul(
      mlx_unwrap(x),
      mlx_unwrap(w),
      mlx_unwrap(scales),
      mlx_unwrap(biases),
      true,
      Int_val(group_size),
      Int_val(bits)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_quantized_matmul(value* argv, int argn) {
  return mlxh_quantized_matmul_impl(
    argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

CAMLprim value mlxh_quantized_matmul_native(
  value x,
  value w,
  value scales,
  value biases,
  value group_size,
  value bits) {
  return mlxh_quantized_matmul_impl(x, w, scales, biases, group_size, bits);
}

CAMLprim value
mlxh_dequantize(value w, value scales, value biases, value group_size, value bits) {
  CAMLparam5(w, scales, biases, group_size, bits);
  CAMLlocal1(res);
  try {
    res = mlx_wrap(mx::dequantize(
      mlx_unwrap(w),
      mlx_unwrap(scales),
      mlx_unwrap(biases),
      Int_val(group_size),
      Int_val(bits)));
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

CAMLprim value mlxh_load_safetensors(value path) {
  CAMLparam1(path);
  CAMLlocal5(res, pair, key, arr, cons);
  try {
    auto loaded = mx::load_safetensors(std::string(String_val(path)));
    res = Val_int(0);
    for (auto& kv : loaded.first) {
      key = caml_copy_string(kv.first.c_str());
      arr = mlx_wrap(kv.second);
      pair = caml_alloc_tuple(2);
      Store_field(pair, 0, key);
      Store_field(pair, 1, arr);
      cons = caml_alloc(2, 0);
      Store_field(cons, 0, pair);
      Store_field(cons, 1, res);
      res = cons;
    }
  }
  MLX_CATCH_ALL
  CAMLreturn(res);
}

}
