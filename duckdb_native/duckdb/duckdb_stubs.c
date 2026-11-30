#include <string.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>

#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/callback.h>
#include <caml/threads.h>

#include "duckdb.h"

#define TAG_BOOL 0
#define TAG_INT 1
#define TAG_FLOAT 2
#define TAG_TEXT 3
#define TAG_BLOB 4

static const value *duckdb_error_exn = NULL;

static CAMLnoret void duckdb_raise(const char *fmt, ...);

static void duckdb_raise(const char *fmt, ...) {
  char buf[512];
  va_list args;
  va_start(args, fmt);
  vsnprintf(buf, sizeof(buf), fmt, args);
  va_end(args);
  if (duckdb_error_exn == NULL) {
    duckdb_error_exn = caml_named_value("Duckdb.Error");
  }
  if (duckdb_error_exn != NULL) {
    caml_raise_with_string(*duckdb_error_exn, buf);
  } else {
    caml_failwith(buf);
  }
}

static value mk_string_variant(int tag, const char *data, size_t len) {
  CAMLparam0();
  CAMLlocal2(block, str);
  block = caml_alloc(1, tag);
  str = caml_alloc_string(len);
  memcpy((char *)String_val(str), data, len);
  Store_field(block, 0, str);
  CAMLreturn(block);
}

static value stringify(duckdb_value v) {
  CAMLparam0();
  CAMLlocal1(result);
  if (v == NULL) {
    duckdb_raise("duckdb: failed to convert value");
  }
  char *s = duckdb_get_varchar(v);
  duckdb_destroy_value(&v);
  if (s == NULL) {
    duckdb_raise("duckdb: failed to render value as string");
  }
  result = mk_string_variant(TAG_TEXT, s, strlen(s));
  duckdb_free(s);
  CAMLreturn(result);
}

static int type_supported(duckdb_type t) {
  switch (t) {
    case DUCKDB_TYPE_BOOLEAN:
    case DUCKDB_TYPE_TINYINT:
    case DUCKDB_TYPE_SMALLINT:
    case DUCKDB_TYPE_INTEGER:
    case DUCKDB_TYPE_BIGINT:
    case DUCKDB_TYPE_UTINYINT:
    case DUCKDB_TYPE_USMALLINT:
    case DUCKDB_TYPE_UINTEGER:
    case DUCKDB_TYPE_UBIGINT:
    case DUCKDB_TYPE_FLOAT:
    case DUCKDB_TYPE_DOUBLE:
    case DUCKDB_TYPE_TIMESTAMP:
    case DUCKDB_TYPE_TIMESTAMP_S:
    case DUCKDB_TYPE_TIMESTAMP_MS:
    case DUCKDB_TYPE_TIMESTAMP_NS:
    case DUCKDB_TYPE_TIMESTAMP_TZ:
    case DUCKDB_TYPE_TIMESTAMP_TZ_NS:
    case DUCKDB_TYPE_DATE:
    case DUCKDB_TYPE_TIME:
    case DUCKDB_TYPE_TIME_NS:
    case DUCKDB_TYPE_TIME_TZ:
    case DUCKDB_TYPE_INTERVAL:
    case DUCKDB_TYPE_HUGEINT:
    case DUCKDB_TYPE_UHUGEINT:
    case DUCKDB_TYPE_VARCHAR:
    case DUCKDB_TYPE_BLOB:
    case DUCKDB_TYPE_DECIMAL:
    case DUCKDB_TYPE_ENUM:
    case DUCKDB_TYPE_UUID:
    case DUCKDB_TYPE_SQLNULL:
    case DUCKDB_TYPE_STRING_LITERAL:
    case DUCKDB_TYPE_INTEGER_LITERAL:
      return 1;
    default:
      return 0;
  }
}

static value extract_cell(duckdb_type tid, duckdb_logical_type lt, void *data,
                          uint64_t *validity, idx_t row) {
  CAMLparam0();
  CAMLlocal1(block);

  if (validity != NULL && !duckdb_validity_row_is_valid(validity, row)) {
    CAMLreturn(Val_int(0));
  }

  switch (tid) {
    case DUCKDB_TYPE_SQLNULL:
      CAMLreturn(Val_int(0));

    case DUCKDB_TYPE_BOOLEAN: {
      bool v = ((const bool *)data)[row];
      block = caml_alloc(1, TAG_BOOL);
      Store_field(block, 0, Val_bool(v));
      CAMLreturn(block);
    }

    case DUCKDB_TYPE_TINYINT:
    case DUCKDB_TYPE_SMALLINT:
    case DUCKDB_TYPE_INTEGER:
    case DUCKDB_TYPE_BIGINT:
    case DUCKDB_TYPE_INTEGER_LITERAL: {
      int64_t v = ((const int64_t *)data)[row];
      if (tid == DUCKDB_TYPE_TINYINT) v = ((const int8_t *)data)[row];
      else if (tid == DUCKDB_TYPE_SMALLINT) v = ((const int16_t *)data)[row];
      else if (tid == DUCKDB_TYPE_INTEGER) v = ((const int32_t *)data)[row];
      if (v >= Min_long && v <= Max_long) {
        block = caml_alloc(1, TAG_INT);
        Store_field(block, 0, Val_long((intnat)v));
        CAMLreturn(block);
      }
      duckdb_timestamp unused;
      (void)unused;
      duckdb_value dv = duckdb_create_int64(v);
      CAMLreturn(stringify(dv));
    }

    case DUCKDB_TYPE_UTINYINT:
    case DUCKDB_TYPE_USMALLINT:
    case DUCKDB_TYPE_UINTEGER:
    case DUCKDB_TYPE_UBIGINT: {
      uint64_t v;
      if (tid == DUCKDB_TYPE_UTINYINT) v = ((const uint8_t *)data)[row];
      else if (tid == DUCKDB_TYPE_USMALLINT) v = ((const uint16_t *)data)[row];
      else if (tid == DUCKDB_TYPE_UINTEGER) v = ((const uint32_t *)data)[row];
      else v = ((const uint64_t *)data)[row];
      if (v <= (uint64_t)Max_long) {
        block = caml_alloc(1, TAG_INT);
        Store_field(block, 0, Val_long((intnat)v));
        CAMLreturn(block);
      }
      duckdb_value dv = duckdb_create_uint64(v);
      CAMLreturn(stringify(dv));
    }

    case DUCKDB_TYPE_FLOAT:
    case DUCKDB_TYPE_DOUBLE: {
      double v;
      if (tid == DUCKDB_TYPE_FLOAT) v = ((const float *)data)[row];
      else v = ((const double *)data)[row];
      block = caml_alloc(1, TAG_FLOAT);
      Store_field(block, 0, caml_copy_double(v));
      CAMLreturn(block);
    }

    case DUCKDB_TYPE_VARCHAR:
    case DUCKDB_TYPE_STRING_LITERAL: {
      duckdb_string_t s = ((const duckdb_string_t *)data)[row];
      idx_t len = duckdb_string_t_length(s);
      const char *p = duckdb_string_t_data(&s);
      CAMLreturn(mk_string_variant(TAG_TEXT, p, len));
    }

    case DUCKDB_TYPE_BLOB: {
      duckdb_string_t s = ((const duckdb_string_t *)data)[row];
      idx_t len = duckdb_string_t_length(s);
      const char *p = duckdb_string_t_data(&s);
      CAMLreturn(mk_string_variant(TAG_BLOB, p, len));
    }

    case DUCKDB_TYPE_DATE: {
      duckdb_date d;
      d.days = ((const int32_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_date(d)));
    }

    case DUCKDB_TYPE_TIME: {
      duckdb_time t;
      t.micros = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_time(t)));
    }

    case DUCKDB_TYPE_TIME_NS: {
      duckdb_time_ns t;
      t.nanos = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_time_ns(t)));
    }

    case DUCKDB_TYPE_TIME_TZ: {
      duckdb_time_tz t;
      t.bits = ((const uint64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_time_tz_value(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP: {
      duckdb_timestamp t;
      t.micros = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP_S: {
      duckdb_timestamp_s t;
      t.seconds = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp_s(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP_MS: {
      duckdb_timestamp_ms t;
      t.millis = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp_ms(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP_NS: {
      duckdb_timestamp_ns t;
      t.nanos = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp_ns(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP_TZ: {
      duckdb_timestamp t;
      t.micros = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp_tz(t)));
    }

    case DUCKDB_TYPE_TIMESTAMP_TZ_NS: {
      duckdb_timestamp_ns t;
      t.nanos = ((const int64_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_timestamp_tz_ns(t)));
    }

    case DUCKDB_TYPE_INTERVAL: {
      duckdb_interval i = ((const duckdb_interval *)data)[row];
      CAMLreturn(stringify(duckdb_create_interval(i)));
    }

    case DUCKDB_TYPE_HUGEINT: {
      duckdb_hugeint h = ((const duckdb_hugeint *)data)[row];
      CAMLreturn(stringify(duckdb_create_hugeint(h)));
    }

    case DUCKDB_TYPE_UHUGEINT: {
      duckdb_uhugeint h = ((const duckdb_uhugeint *)data)[row];
      CAMLreturn(stringify(duckdb_create_uhugeint(h)));
    }

    case DUCKDB_TYPE_UUID: {
      duckdb_uhugeint h = ((const duckdb_uhugeint *)data)[row];
      CAMLreturn(stringify(duckdb_create_uuid(h)));
    }

    case DUCKDB_TYPE_DECIMAL: {
      uint8_t width = duckdb_decimal_width(lt);
      duckdb_decimal d;
      d.width = width;
      d.scale = duckdb_decimal_scale(lt);
      if (width <= 18) {
        int64_t raw = ((const int64_t *)data)[row];
        d.value.lower = (uint64_t)raw;
        d.value.upper = (raw < 0) ? -1 : 0;
      } else {
        d.value = ((const duckdb_hugeint *)data)[row];
      }
      CAMLreturn(stringify(duckdb_create_decimal(d)));
    }

    case DUCKDB_TYPE_ENUM: {
      uint32_t dict_size = duckdb_enum_dictionary_size(lt);
      uint64_t idx;
      if (dict_size <= 255) idx = ((const uint8_t *)data)[row];
      else if (dict_size <= 65535) idx = ((const uint16_t *)data)[row];
      else idx = ((const uint32_t *)data)[row];
      CAMLreturn(stringify(duckdb_create_enum_value(lt, idx)));
    }

    default:
      duckdb_raise("duckdb: unsupported column type %d; cast it in SQL, e.g. "
                   "CAST(col AS VARCHAR)",
                   (int)tid);
  }
}

static value materialize_result(duckdb_result *result) {
  CAMLparam0();
  CAMLlocal5(tuple, names, acc, row, data);
  idx_t ncols = duckdb_column_count(result);

  names = caml_alloc(ncols, 0);
  for (idx_t c = 0; c < ncols; c++) {
    const char *nm = duckdb_column_name(result, c);
    Store_field(names, c, caml_copy_string(nm != NULL ? nm : ""));
  }

  idx_t cap = 256;
  idx_t count = 0;
  acc = caml_alloc(cap, 0);

  if (ncols > 0) {
    duckdb_data_chunk chunk;
    while ((chunk = duckdb_fetch_chunk(*result)) != NULL) {
      idx_t nrows = duckdb_data_chunk_get_size(chunk);
      if (nrows > 0) {
        duckdb_vector *vecs =
            (duckdb_vector *)malloc(ncols * sizeof(duckdb_vector));
        duckdb_logical_type *lts =
            (duckdb_logical_type *)malloc(ncols * sizeof(duckdb_logical_type));
        void **datas = (void **)malloc(ncols * sizeof(void *));
        uint64_t **valids = (uint64_t **)malloc(ncols * sizeof(uint64_t *));
        duckdb_type *tids = (duckdb_type *)malloc(ncols * sizeof(duckdb_type));
        for (idx_t c = 0; c < ncols; c++) {
          vecs[c] = duckdb_data_chunk_get_vector(chunk, c);
          lts[c] = duckdb_vector_get_column_type(vecs[c]);
          tids[c] = duckdb_get_type_id(lts[c]);
          datas[c] = duckdb_vector_get_data(vecs[c]);
          valids[c] = duckdb_vector_get_validity(vecs[c]);
        }
        int ok = 1;
        for (idx_t c = 0; c < ncols; c++) {
          if (!type_supported(tids[c])) {
            ok = 0;
            break;
          }
        }
        if (ok) {
          for (idx_t r = 0; r < nrows; r++) {
            row = caml_alloc(ncols, 0);
            for (idx_t c = 0; c < ncols; c++) {
              Store_field(row, c,
                          extract_cell(tids[c], lts[c], datas[c], valids[c], r));
            }
            if (count == cap) {
              idx_t new_cap = cap * 2;
              value nacc = caml_alloc(new_cap, 0);
              for (idx_t i = 0; i < cap; i++) Store_field(nacc, i, Field(acc, i));
              acc = nacc;
              cap = new_cap;
            }
            Store_field(acc, count, row);
            count++;
          }
        }
        for (idx_t c = 0; c < ncols; c++) {
          duckdb_destroy_logical_type(&lts[c]);
        }
        free(vecs);
        free(lts);
        free(datas);
        free(valids);
        free(tids);
        if (!ok) {
          duckdb_destroy_data_chunk(&chunk);
          duckdb_raise("duckdb: result contains an unsupported column type; "
                       "cast it in SQL, e.g. CAST(col AS VARCHAR)");
        }
      }
      duckdb_destroy_data_chunk(&chunk);
    }
  } else {
    duckdb_data_chunk chunk;
    while ((chunk = duckdb_fetch_chunk(*result)) != NULL) {
      duckdb_destroy_data_chunk(&chunk);
    }
  }

  data = caml_alloc(count, 0);
  for (idx_t i = 0; i < count; i++) Store_field(data, i, Field(acc, i));

  tuple = caml_alloc(3, 0);
  Store_field(tuple, 0, names);
  Store_field(tuple, 1, data);
  Store_field(tuple, 2, Val_long(duckdb_rows_changed(result)));
  CAMLreturn(tuple);
}

CAMLprim value duckdb_open_stub(value path_opt) {
  CAMLparam1(path_opt);
  const char *path = Is_none(path_opt) ? NULL : String_val(Some_val(path_opt));
  char *path_c = path != NULL ? strdup(path) : NULL;
  duckdb_database db;
  char *err = NULL;
  duckdb_state st;
  caml_release_runtime_system();
  st = duckdb_open_ext(path_c, &db, NULL, &err);
  caml_acquire_runtime_system();
  free(path_c);
  if (st == DuckDBError) {
    const char *msg = err != NULL ? err : "failed to open database";
    duckdb_raise("duckdb: %s", msg);
  }
  if (err != NULL) duckdb_free(err);
  CAMLreturn(caml_copy_nativeint((intnat)db));
}

CAMLprim value duckdb_close_stub(value h) {
  duckdb_database db = (duckdb_database)Nativeint_val(h);
  duckdb_close(&db);
  return Val_unit;
}

CAMLprim value duckdb_connect_stub(value h) {
  CAMLparam1(h);
  duckdb_database db = (duckdb_database)Nativeint_val(h);
  duckdb_connection con;
  duckdb_state st;
  caml_release_runtime_system();
  st = duckdb_connect(db, &con);
  caml_acquire_runtime_system();
  if (st == DuckDBError) {
    duckdb_raise("duckdb: failed to connect");
  }
  CAMLreturn(caml_copy_nativeint((intnat)con));
}

CAMLprim value duckdb_disconnect_stub(value h) {
  duckdb_connection con = (duckdb_connection)Nativeint_val(h);
  duckdb_disconnect(&con);
  return Val_unit;
}

CAMLprim value duckdb_query_stub(value h, value sql) {
  CAMLparam2(h, sql);
  CAMLlocal1(tuple);
  duckdb_connection con = (duckdb_connection)Nativeint_val(h);
  char *sql_c = strdup(String_val(sql));
  duckdb_result result;
  duckdb_state st;
  caml_release_runtime_system();
  st = duckdb_query(con, sql_c, &result);
  caml_acquire_runtime_system();
  free(sql_c);
  if (st == DuckDBError) {
    const char *err = duckdb_result_error(&result);
    duckdb_destroy_result(&result);
    duckdb_raise("duckdb: %s", err != NULL ? err : "query failed");
  }
  tuple = materialize_result(&result);
  duckdb_destroy_result(&result);
  CAMLreturn(tuple);
}

CAMLprim value duckdb_prepare_stub(value h, value sql) {
  CAMLparam2(h, sql);
  duckdb_connection con = (duckdb_connection)Nativeint_val(h);
  char *sql_c = strdup(String_val(sql));
  duckdb_prepared_statement stmt;
  duckdb_state st;
  caml_release_runtime_system();
  st = duckdb_prepare(con, sql_c, &stmt);
  caml_acquire_runtime_system();
  free(sql_c);
  if (st == DuckDBError) {
    const char *err = duckdb_prepare_error(stmt);
    duckdb_destroy_prepare(&stmt);
    duckdb_raise("duckdb: %s", err != NULL ? err : "failed to prepare statement");
  }
  CAMLreturn(caml_copy_nativeint((intnat)stmt));
}

CAMLprim value duckdb_destroy_prepare_stub(value h) {
  duckdb_prepared_statement stmt = (duckdb_prepared_statement)Nativeint_val(h);
  duckdb_destroy_prepare(&stmt);
  return Val_unit;
}

CAMLprim value duckdb_nparams_stub(value h) {
  duckdb_prepared_statement stmt = (duckdb_prepared_statement)Nativeint_val(h);
  return Val_long(duckdb_nparams(stmt));
}

CAMLprim value duckdb_clear_bindings_stub(value h) {
  duckdb_prepared_statement stmt = (duckdb_prepared_statement)Nativeint_val(h);
  duckdb_clear_bindings(stmt);
  return Val_unit;
}

CAMLprim value duckdb_bind_one_stub(value h, value idx, value w) {
  CAMLparam3(h, idx, w);
  duckdb_prepared_statement stmt = (duckdb_prepared_statement)Nativeint_val(h);
  idx_t param_idx = (idx_t)Long_val(idx);
  duckdb_value v = NULL;
  if (Is_block(w)) {
    switch (Tag_val(w)) {
      case TAG_BOOL:
        v = duckdb_create_bool(Bool_val(Field(w, 0)));
        break;
      case TAG_INT:
        v = duckdb_create_int64((int64_t)Long_val(Field(w, 0)));
        break;
      case TAG_FLOAT:
        v = duckdb_create_double(Double_val(Field(w, 0)));
        break;
      case TAG_TEXT:
        v = duckdb_create_varchar_length(String_val(Field(w, 0)),
                                         caml_string_length(Field(w, 0)));
        break;
      case TAG_BLOB:
        v = duckdb_create_blob((const uint8_t *)String_val(Field(w, 0)),
                               caml_string_length(Field(w, 0)));
        break;
      default:
        duckdb_raise("duckdb: bad bind value tag %d", Tag_val(w));
    }
  } else {
    v = duckdb_create_null_value();
  }
  if (v == NULL) {
    duckdb_raise("duckdb: failed to create bind value");
  }
  duckdb_state st = duckdb_bind_value(stmt, param_idx, v);
  duckdb_destroy_value(&v);
  if (st == DuckDBError) {
    duckdb_raise("duckdb: failed to bind parameter %llu",
                 (unsigned long long)param_idx);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value duckdb_execute_prepared_stub(value h) {
  CAMLparam1(h);
  CAMLlocal1(tuple);
  duckdb_prepared_statement stmt = (duckdb_prepared_statement)Nativeint_val(h);
  duckdb_result result;
  duckdb_state st;
  caml_release_runtime_system();
  st = duckdb_execute_prepared(stmt, &result);
  caml_acquire_runtime_system();
  if (st == DuckDBError) {
    const char *err = duckdb_result_error(&result);
    duckdb_destroy_result(&result);
    duckdb_raise("duckdb: %s", err != NULL ? err : "execute failed");
  }
  tuple = materialize_result(&result);
  duckdb_destroy_result(&result);
  CAMLreturn(tuple);
}
