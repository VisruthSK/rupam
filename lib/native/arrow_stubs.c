#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef _WIN32
#include <windows.h>
#else
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include "nanoarrow/nanoarrow.h"
#include "nanoarrow/nanoarrow_ipc.h"

typedef struct {
  uint8_t *data;
  int64_t size;
#ifdef _WIN32
  HANDLE file;
  HANDLE mapping;
#endif
  struct ArrowIpcDecoder decoder;
  struct ArrowSchema schema;
  int64_t batches;
  struct ArrowIpcFileBlock *blocks;
  int64_t *starts;
  uint8_t *validated;
  int64_t *per_second;
  int64_t rows;
  int open;
} result;

#define Result_val(v) (*((result **)Data_custom_val(v)))

static void unmap(result *r) {
#ifdef _WIN32
  if (r->data) UnmapViewOfFile(r->data);
  if (r->mapping) CloseHandle(r->mapping);
  if (r->file && r->file != INVALID_HANDLE_VALUE) CloseHandle(r->file);
#else
  if (r->data && r->data != MAP_FAILED) munmap(r->data, r->size);
#endif
}

static void release(result *r) {
  if (!r->open) return;
  r->open = 0;
  ArrowIpcDecoderReset(&r->decoder);
  if (r->schema.release) r->schema.release(&r->schema);
  free(r->blocks);
  free(r->starts);
  free(r->validated);
  free(r->per_second);
  unmap(r);
}

static void finalize(value v) {
  result *r = Result_val(v);
  if (r) {
    release(r);
    free(r);
  }
}

static struct custom_operations operations = {
    "rupam.arrow_result", finalize, custom_compare_default, custom_hash_default,
    custom_serialize_default, custom_deserialize_default, custom_compare_ext_default,
    custom_fixed_length_default};

static void fail(result *r, const char *message) {
  release(r);
  free(r);
  caml_failwith(message);
}

static int map(result *r, const char *path) {
#ifdef _WIN32
  r->file = CreateFileA(path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_DELETE, NULL,
                        OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
  if (r->file == INVALID_HANDLE_VALUE) return 0;
  LARGE_INTEGER size;
  if (!GetFileSizeEx(r->file, &size)) return 0;
  r->size = size.QuadPart;
  r->mapping = CreateFileMappingA(r->file, NULL, PAGE_READONLY, 0, 0, NULL);
  if (!r->mapping) return 0;
  r->data = MapViewOfFile(r->mapping, FILE_MAP_READ, 0, 0, 0);
  return r->data != NULL;
#else
  int fd = open(path, O_RDONLY);
  if (fd < 0) return 0;
  struct stat st;
  if (fstat(fd, &st) != 0) {
    close(fd);
    return 0;
  }
  r->size = st.st_size;
  r->data = mmap(NULL, r->size, PROT_READ, MAP_PRIVATE, fd, 0);
  close(fd);
  return r->data != MAP_FAILED;
#endif
}

static struct ArrowBufferView view(const uint8_t *data, int64_t size) {
  struct ArrowBufferView v;
  v.data.as_uint8 = data;
  v.size_bytes = size;
  return v;
}

static struct ArrowArrayView *decode(result *r, int64_t i, struct ArrowError *error) {
  struct ArrowIpcFileBlock *b = &r->blocks[i];
  struct ArrowBufferView header = view(r->data + b->offset, b->metadata_length);
  struct ArrowBufferView body =
      view(r->data + b->offset + b->metadata_length, b->body_length);
  struct ArrowArrayView *out = NULL;
  if (ArrowIpcDecoderDecodeHeader(&r->decoder, header, error) != NANOARROW_OK) return NULL;
  if (ArrowIpcDecoderDecodeArrayView(&r->decoder, body, -1, &out, error) != NANOARROW_OK)
    return NULL;
  return out;
}

static struct ArrowArrayView *batch(result *r, int64_t i, struct ArrowError *error) {
  struct ArrowArrayView *out = decode(r, i, error);
  if (out && !r->validated[i]) {
    if (ArrowArrayViewValidate(out, NANOARROW_VALIDATION_LEVEL_FULL, error) != NANOARROW_OK)
      return NULL;
    r->validated[i] = 1;
  }
  return out;
}

static int within(const result *r, const struct ArrowIpcFileBlock *b) {
  return b->offset >= 0 && b->metadata_length >= 0 && b->body_length >= 0 &&
         b->offset <= r->size && b->metadata_length <= r->size - b->offset &&
         b->body_length <= r->size - b->offset - b->metadata_length;
}

static struct ArrowArrayView *verified_batch(result *r, int64_t i, struct ArrowError *error) {
  struct ArrowIpcFileBlock *b = &r->blocks[i];
  if (!within(r, b)) return NULL;
  if (ArrowIpcDecoderVerifyHeader(&r->decoder, view(r->data + b->offset, b->metadata_length),
                                  error) != NANOARROW_OK)
    return NULL;
  return decode(r, i, error);
}

static int64_t time_units_per_second(struct ArrowSchema *column) {
  struct ArrowSchemaView v;
  if (ArrowSchemaViewInit(&v, column, NULL) != NANOARROW_OK) return 1;
  if (v.type != NANOARROW_TYPE_TIME32 && v.type != NANOARROW_TYPE_TIME64) return 1;
  switch (v.time_unit) {
    case NANOARROW_TIME_UNIT_MILLI: return 1000;
    case NANOARROW_TIME_UNIT_MICRO: return 1000000;
    case NANOARROW_TIME_UNIT_NANO: return 1000000000;
    default: return 1;
  }
}

CAMLprim value rupam_arrow_open(value path) {
  CAMLparam1(path);
  CAMLlocal1(handle);
  struct ArrowError error;
  result *r = calloc(1, sizeof(result));
  if (!r || !map(r, String_val(path))) {
    if (r) unmap(r);
    free(r);
    caml_failwith("Cannot map the result file");
  }
  r->open = 1;
  ArrowIpcDecoderInit(&r->decoder);
  struct ArrowBufferView whole = view(r->data, r->size);
  if (ArrowIpcDecoderVerifyFooter(&r->decoder, whole, &error) != NANOARROW_OK ||
      ArrowIpcDecoderDecodeFooter(&r->decoder, whole, &error) != NANOARROW_OK)
    fail(r, "The result file has no valid Arrow footer");
  struct ArrowIpcFooter *footer = r->decoder.footer;
  if (ArrowSchemaDeepCopy(&footer->schema, &r->schema) != NANOARROW_OK)
    fail(r, "Cannot copy the result schema");
  struct ArrowSchema decoding;
  if (ArrowSchemaDeepCopy(&footer->schema, &decoding) != NANOARROW_OK ||
      ArrowIpcDecoderSetSchema(&r->decoder, &decoding, &error) != NANOARROW_OK)
    fail(r, "Unsupported result schema");
  r->batches = footer->record_batch_blocks.size_bytes / sizeof(struct ArrowIpcFileBlock);
  r->blocks = malloc(sizeof(struct ArrowIpcFileBlock) * (r->batches + 1));
  r->starts = malloc(sizeof(int64_t) * (r->batches + 1));
  r->validated = calloc(r->batches + 1, 1);
  memcpy(r->blocks, footer->record_batch_blocks.data, footer->record_batch_blocks.size_bytes);
  r->per_second = malloc(sizeof(int64_t) * (r->schema.n_children + 1));
  for (int64_t i = 0; i < r->schema.n_children; i++)
    r->per_second[i] = time_units_per_second(r->schema.children[i]);
  r->rows = 0;
  for (int64_t i = 0; i < r->batches; i++) {
    r->starts[i] = r->rows;
    struct ArrowArrayView *v = verified_batch(r, i, &error);
    /* A corrupt length must not size an allocation: the buffers have to hold it. */
    if (!v || v->length < 0 || v->length > Max_long - r->rows ||
        ArrowArrayViewValidate(v, NANOARROW_VALIDATION_LEVEL_DEFAULT, &error) != NANOARROW_OK)
      fail(r, "The result file has an unreadable batch");
    r->rows += v->length;
  }
  r->starts[r->batches] = r->rows;
  handle = caml_alloc_custom(&operations, sizeof(result *), 0, 1);
  Result_val(handle) = r;
  CAMLreturn(handle);
}

static result *live(value handle) {
  result *r = Result_val(handle);
  if (!r || !r->open) caml_failwith("The result was released");
  return r;
}

CAMLprim value rupam_arrow_rows(value handle) {
  return Val_long(live(handle)->rows);
}

CAMLprim value rupam_arrow_names(value handle) {
  CAMLparam1(handle);
  CAMLlocal1(names);
  result *r = live(handle);
  names = caml_alloc(r->schema.n_children, 0);
  for (int64_t i = 0; i < r->schema.n_children; i++)
    Store_field(names, i, caml_copy_string(r->schema.children[i]->name));
  CAMLreturn(names);
}

static value cell(struct ArrowArrayView *column, int64_t i, int64_t per_second) {
  char text[64];
  if (ArrowArrayViewIsNull(column, i)) return Val_none;
  if (column->dictionary) {
    struct ArrowStringView s =
        ArrowArrayViewGetStringUnsafe(column->dictionary, ArrowArrayViewGetIntUnsafe(column, i));
    return caml_alloc_some(caml_alloc_initialized_string(s.size_bytes, s.data));
  }
  switch (column->storage_type) {
    case NANOARROW_TYPE_BOOL:
      return caml_alloc_some(
          caml_copy_string(ArrowArrayViewGetIntUnsafe(column, i) ? "true" : "false"));
    case NANOARROW_TYPE_INT8:
    case NANOARROW_TYPE_INT16:
    case NANOARROW_TYPE_INT32:
    case NANOARROW_TYPE_INT64:
    case NANOARROW_TYPE_UINT8:
    case NANOARROW_TYPE_UINT16:
    case NANOARROW_TYPE_UINT32:
      snprintf(text, sizeof text, "%" PRId64, ArrowArrayViewGetIntUnsafe(column, i) / per_second);
      return caml_alloc_some(caml_copy_string(text));
    case NANOARROW_TYPE_HALF_FLOAT:
    case NANOARROW_TYPE_FLOAT:
    case NANOARROW_TYPE_DOUBLE:
      snprintf(text, sizeof text, "%.17g", ArrowArrayViewGetDoubleUnsafe(column, i));
      return caml_alloc_some(caml_copy_string(text));
    case NANOARROW_TYPE_STRING:
    case NANOARROW_TYPE_LARGE_STRING:
    case NANOARROW_TYPE_STRING_VIEW: {
      struct ArrowStringView s = ArrowArrayViewGetStringUnsafe(column, i);
      return caml_alloc_some(caml_alloc_initialized_string(s.size_bytes, s.data));
    }
    default:
      return caml_alloc_some(caml_copy_string("?"));
  }
}

CAMLprim value rupam_arrow_cells(value handle, value v_offset, value v_limit, value v_columns) {
  CAMLparam4(handle, v_offset, v_limit, v_columns);
  CAMLlocal3(columns, column, c);
  struct ArrowError error;
  result *r = live(handle);
  int64_t offset = Long_val(v_offset);
  int64_t limit = Long_val(v_limit);
  if (offset < 0) offset = 0;
  if (offset > r->rows) offset = r->rows;
  if (limit > r->rows - offset) limit = r->rows - offset;
  if (limit < 0) limit = 0;
  int64_t width = Wosize_val(v_columns);
  for (int64_t j = 0; j < width; j++)
    if (Long_val(Field(v_columns, j)) < 0 || Long_val(Field(v_columns, j)) >= r->schema.n_children)
      caml_invalid_argument("column index");
  columns = caml_alloc(width, 0);
  for (int64_t j = 0; j < width; j++) Store_field(columns, j, caml_alloc(limit, 0));
  int64_t row = offset;
  int64_t low = 0, high = r->batches;
  while (low < high) {
    int64_t mid = low + (high - low) / 2;
    if (r->starts[mid + 1] <= row) low = mid + 1; else high = mid;
  }
  int64_t b = low;
  while (row < offset + limit && b < r->batches) {
    struct ArrowArrayView *v = batch(r, b, &error);
    if (!v) caml_failwith("The result file has an unreadable batch");
    int64_t end = r->starts[b + 1];
    for (; row < end && row < offset + limit; row++) {
      for (int64_t j = 0; j < width; j++) {
        int64_t k = Long_val(Field(v_columns, j));
        c = cell(v->children[k], row - r->starts[b], r->per_second[k]);
        column = Field(columns, j);
        Store_field(column, row - offset, c);
      }
    }
    b++;
  }
  CAMLreturn(columns);
}

static value typed(struct ArrowArrayView *column, struct ArrowSchema *schema, int64_t row,
                   int64_t per_second) {
  CAMLparam0();
  CAMLlocal3(payload, answer, part);
  if (ArrowArrayViewIsNull(column, row)) CAMLreturn(Val_int(0));
  if (column->dictionary) {
    row = ArrowArrayViewGetIntUnsafe(column, row);
    column = column->dictionary;
    if (ArrowArrayViewIsNull(column, row)) CAMLreturn(Val_int(0));
  }
  int tag;
  switch (column->storage_type) {
    case NANOARROW_TYPE_BOOL:
      tag = 0;
      payload = Val_bool(ArrowArrayViewGetIntUnsafe(column, row));
      break;
    case NANOARROW_TYPE_INT8: case NANOARROW_TYPE_INT16:
    case NANOARROW_TYPE_INT32: case NANOARROW_TYPE_INT64:
    case NANOARROW_TYPE_UINT8: case NANOARROW_TYPE_UINT16: case NANOARROW_TYPE_UINT32:
      tag = 1;
      payload = caml_copy_int64(ArrowArrayViewGetIntUnsafe(column, row) / per_second);
      break;
    case NANOARROW_TYPE_HALF_FLOAT: case NANOARROW_TYPE_FLOAT: case NANOARROW_TYPE_DOUBLE:
      tag = 2;
      payload = caml_copy_double(ArrowArrayViewGetDoubleUnsafe(column, row));
      break;
    case NANOARROW_TYPE_STRING: case NANOARROW_TYPE_LARGE_STRING:
    case NANOARROW_TYPE_STRING_VIEW: {
      struct ArrowStringView s = ArrowArrayViewGetStringUnsafe(column, row);
      tag = 3;
      payload = caml_alloc_initialized_string(s.size_bytes, s.data);
      break;
    }
    case NANOARROW_TYPE_LIST: case NANOARROW_TYPE_LARGE_LIST: {
      int64_t start = ArrowArrayViewListChildOffset(column, row);
      int64_t length = ArrowArrayViewListChildOffset(column, row + 1) - start;
      int64_t units = time_units_per_second(schema->children[0]);
      tag = 6;
      payload = caml_alloc(length, 0);
      for (int64_t i = 0; i < length; i++) {
        part = typed(column->children[0], schema->children[0], start + i, units);
        Store_field(payload, i, part);
      }
      break;
    }
    case NANOARROW_TYPE_STRUCT:
      tag = 7;
      payload = caml_alloc(column->n_children, 0);
      for (int64_t i = 0; i < column->n_children; i++) {
        struct ArrowSchema *field = schema->children[i];
        part = caml_alloc(2, 0);
        Store_field(payload, i, part);
        Store_field(part, 0, caml_copy_string(field->name));
        answer = typed(column->children[i], field, row, time_units_per_second(field));
        Store_field(part, 1, answer);
      }
      break;
    default: CAMLreturn(Val_int(1));
  }
  answer = caml_alloc(1, tag);
  Store_field(answer, 0, payload);
  CAMLreturn(answer);
}

CAMLprim value rupam_arrow_value(value handle, value v_row, value v_col) {
  CAMLparam3(handle, v_row, v_col);
  result *r = live(handle);
  int64_t row = Long_val(v_row), col = Long_val(v_col);
  if (row < 0 || row >= r->rows || col < 0 || col >= r->schema.n_children)
    caml_invalid_argument("cell index");
  int64_t low = 0, high = r->batches;
  while (low < high) {
    int64_t mid = low + (high - low) / 2;
    if (r->starts[mid + 1] <= row) low = mid + 1; else high = mid;
  }
  struct ArrowError error;
  struct ArrowArrayView *v = batch(r, low, &error);
  if (!v) caml_failwith("The result file has an unreadable batch");
  struct ArrowArrayView *column = v->children[col];
  CAMLreturn(typed(column, r->schema.children[col], row - r->starts[low], r->per_second[col]));
}

CAMLprim value rupam_arrow_close(value handle) {
  result *r = Result_val(handle);
  if (r) release(r);
  return Val_unit;
}

static int numeric(struct ArrowArrayView *c) {
  switch (c->storage_type) {
    case NANOARROW_TYPE_INT8:
    case NANOARROW_TYPE_INT16:
    case NANOARROW_TYPE_INT32:
    case NANOARROW_TYPE_INT64:
    case NANOARROW_TYPE_UINT8:
    case NANOARROW_TYPE_UINT16:
    case NANOARROW_TYPE_UINT32:
    case NANOARROW_TYPE_FLOAT:
    case NANOARROW_TYPE_DOUBLE:
      return 1;
    default:
      return 0;
  }
}

CAMLprim value rupam_arrow_numbers(value handle, value v_column, value v_size) {
  CAMLparam3(handle, v_column, v_size);
  CAMLlocal1(numbers);
  struct ArrowError error;
  result *r = live(handle);
  int64_t j = Long_val(v_column);
  int64_t count = 0;
  numbers = caml_alloc_float_array(Long_val(v_size));
  for (int64_t b = 0; b < r->batches; b++) {
    struct ArrowArrayView *v = batch(r, b, &error);
    if (!v) caml_failwith("The result file has an unreadable batch");
    struct ArrowArrayView *c = v->children[j];
    if (!numeric(c)) caml_failwith("Expected a numeric column");
    for (int64_t i = 0; i < c->length; i++) {
      if (ArrowArrayViewIsNull(c, i)) continue;
      Store_double_field(numbers, count++, ArrowArrayViewGetDoubleUnsafe(c, i));
    }
  }
  CAMLreturn(numbers);
}

CAMLprim value rupam_arrow_histogram(value handle, value v_column, value v_bins) {
  CAMLparam3(handle, v_column, v_bins);
  CAMLlocal2(out, counts);
  struct ArrowError error;
  result *r = live(handle);
  int64_t j = Long_val(v_column);
  int64_t bins = Long_val(v_bins);
  double low = 0, high = 0;
  int64_t present = 0, missing = 0;
  for (int pass = 0; pass < 2; pass++) {
    int64_t *tally = pass ? calloc(bins, sizeof(int64_t)) : NULL;
    for (int64_t b = 0; b < r->batches; b++) {
      struct ArrowArrayView *v = batch(r, b, &error);
      if (!v) caml_failwith("The result file has an unreadable batch");
      struct ArrowArrayView *c = v->children[j];
      if (!numeric(c)) caml_failwith("!hist needs a numeric column");
      for (int64_t i = 0; i < c->length; i++) {
        if (ArrowArrayViewIsNull(c, i)) {
          if (!pass) missing++;
          continue;
        }
        double x = ArrowArrayViewGetDoubleUnsafe(c, i);
        if (!pass) {
          if (present == 0 || x < low) low = x;
          if (present == 0 || x > high) high = x;
          present++;
        } else {
          double span = high / 2 - low / 2;
          double position = span > 0 ? (x / 2 - low / 2) / span * bins : 0;
          int64_t k = position >= bins ? bins - 1 : position > 0 ? (int64_t)position : 0;
          tally[k]++;
        }
      }
    }
    if (pass) {
      counts = caml_alloc(bins, 0);
      for (int64_t k = 0; k < bins; k++) Store_field(counts, k, Val_long(tally[k]));
      free(tally);
    }
  }
  out = caml_alloc_tuple(4);
  Store_field(out, 0, caml_copy_double(low));
  Store_field(out, 1, caml_copy_double(high));
  Store_field(out, 2, counts);
  Store_field(out, 3, Val_long(missing));
  CAMLreturn(out);
}

CAMLprim value rupam_distinct_floats(value values) {
  CAMLparam1(values);
  size_t n = Wosize_val(values) / Double_wosize;
  size_t capacity = 16;
  while (capacity < 2 * n) capacity <<= 1;
  uint64_t *slots = malloc(capacity * sizeof(uint64_t));
  unsigned char *used = calloc(capacity, 1);
  if (!slots || !used) {
    free(slots);
    free(used);
    caml_raise_out_of_memory();
  }
  intnat distinct = 0;
  for (size_t i = 0; i < n; i++) {
    double d = Double_flat_field(values, i);
    if (d == 0) d = 0.0;
    uint64_t bits;
    memcpy(&bits, &d, sizeof bits);
    uint64_t h = bits * UINT64_C(0x9E3779B97F4A7C15);
    size_t s = (size_t)(h ^ (h >> 32)) & (capacity - 1);
    while (used[s] && slots[s] != bits) s = (s + 1) & (capacity - 1);
    if (!used[s]) {
      used[s] = 1;
      slots[s] = bits;
      distinct++;
    }
  }
  free(slots);
  free(used);
  CAMLreturn(Val_long(distinct));
}
