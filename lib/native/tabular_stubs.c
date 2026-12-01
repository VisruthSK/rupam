#include <stdint.h>
#include <string.h>

#include <caml/bigarray.h>
#include <caml/mlvalues.h>

#if defined(__x86_64__)
#include <immintrin.h>
#elif defined(__aarch64__)
#include <arm_neon.h>
#endif

#define BLOCK 64
#define INLINE static inline __attribute__((always_inline))

enum { INT = 1, FLOAT = 2, BOOL = 4, DATE = 8, NOT_A_NUMBER = 16, INFINITE = 32 };

struct masks {
  uint64_t separators, newlines, returns, quotes;
  int ascii;
};

#if defined(__x86_64__)

__attribute__((target("avx2"))) static inline uint64_t equal_avx2(__m256i a, __m256i b,
                                                                  __m256i byte) {
  uint32_t low = (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(a, byte));
  uint32_t high = (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(b, byte));
  return (uint64_t)high << 32 | low;
}

__attribute__((target("avx2"))) static inline struct masks masks_avx2(const uint8_t *p,
                                                                      uint8_t separator) {
  __m256i a = _mm256_loadu_si256((const __m256i *)p);
  __m256i b = _mm256_loadu_si256((const __m256i *)(p + 32));
  struct masks m;
  m.separators = equal_avx2(a, b, _mm256_set1_epi8((char)separator));
  m.newlines = equal_avx2(a, b, _mm256_set1_epi8('\n'));
  m.returns = equal_avx2(a, b, _mm256_set1_epi8('\r'));
  m.quotes = equal_avx2(a, b, _mm256_set1_epi8('"'));
  m.ascii = _mm256_movemask_epi8(_mm256_or_si256(a, b)) == 0;
  return m;
}

INLINE uint64_t equal_base(const __m128i v[4], uint8_t byte) {
  __m128i x = _mm_set1_epi8((char)byte);
  uint64_t mask = 0;
  for (int i = 0; i < 4; i++)
    mask |= (uint64_t)(uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v[i], x)) << (16 * i);
  return mask;
}

INLINE struct masks masks_base(const uint8_t *p, uint8_t separator) {
  __m128i v[4];
  for (int i = 0; i < 4; i++) v[i] = _mm_loadu_si128((const __m128i *)(p + 16 * i));
  __m128i any = _mm_or_si128(_mm_or_si128(v[0], v[1]), _mm_or_si128(v[2], v[3]));
  struct masks m = {equal_base(v, separator), equal_base(v, '\n'), equal_base(v, '\r'),
                    equal_base(v, '"'), _mm_movemask_epi8(any) == 0};
  return m;
}

#elif defined(__aarch64__)

INLINE uint64_t equal_base(const uint8x16_t v[4], uint8_t byte) {
  const uint8x16_t bits = {1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128};
  uint8x16_t x = vdupq_n_u8(byte);
  uint8x16_t a = vpaddq_u8(vandq_u8(vceqq_u8(v[0], x), bits), vandq_u8(vceqq_u8(v[1], x), bits));
  uint8x16_t b = vpaddq_u8(vandq_u8(vceqq_u8(v[2], x), bits), vandq_u8(vceqq_u8(v[3], x), bits));
  a = vpaddq_u8(a, b);
  a = vpaddq_u8(a, a);
  return vgetq_lane_u64(vreinterpretq_u64_u8(a), 0);
}

INLINE struct masks masks_base(const uint8_t *p, uint8_t separator) {
  uint8x16_t v[4];
  for (int i = 0; i < 4; i++) v[i] = vld1q_u8(p + 16 * i);
  uint8x16_t any = vorrq_u8(vorrq_u8(v[0], v[1]), vorrq_u8(v[2], v[3]));
  struct masks m = {equal_base(v, separator), equal_base(v, '\n'), equal_base(v, '\r'),
                    equal_base(v, '"'), vmaxvq_u8(any) < 0x80};
  return m;
}

#else

INLINE struct masks masks_base(const uint8_t *p, uint8_t separator) {
  struct masks m = {0, 0, 0, 0, 1};
  for (int i = 0; i < BLOCK; i++) {
    m.separators |= (uint64_t)(p[i] == separator) << i;
    m.newlines |= (uint64_t)(p[i] == '\n') << i;
    m.returns |= (uint64_t)(p[i] == '\r') << i;
    m.quotes |= (uint64_t)(p[i] == '"') << i;
    m.ascii &= p[i] < 0x80;
  }
  return m;
}

#endif

INLINE uint64_t prefix_xor(uint64_t x) {
  for (int shift = 1; shift < BLOCK; shift *= 2) x ^= x << shift;
  return x;
}

INLINE uint64_t load(const uint8_t *p) {
  uint64_t w;
  memcpy(&w, p, sizeof w);
  return w;
}

INLINE int is(const uint8_t *p, size_t n, const char *word, size_t length) {
  return n == length && memcmp(p, word, length) == 0;
}

#define IS(word) is(p, n, word, sizeof(word) - 1)

INLINE int digit(uint8_t c) { return (uint8_t)(c - '0') < 10; }

INLINE const uint8_t *digits(const uint8_t *p, const uint8_t *end) {
  const uint64_t high = 0xF0F0F0F0F0F0F0F0u, zeros = 0x3030303030303030u,
                 sixes = 0x0606060606060606u;
  while (end - p >= 8) {
    uint64_t w = load(p);
    if ((w & high) != zeros || ((w + sixes) & high) != zeros) break;
    p += 8;
  }
  while (p < end && digit(*p)) p++;
  return p;
}

static int number(const uint8_t *p, size_t n) {
  const uint8_t *end = p + n;
  const uint8_t *first = *p == '-' ? p + 1 : p;
  const uint8_t *q = digits(first, end);
  size_t whole = (size_t)(q - first);
  if (whole == 0 || (whole > 1 && *first == '0')) return 0;
  if (q == end) {
    int fits = whole < 19 || (whole == 19 && memcmp(first, "9223372036854775807", 19) <= 0);
    return fits ? INT | FLOAT : 0;
  }
  if (*q == '.') {
    const uint8_t *fraction = q + 1;
    q = digits(fraction, end);
    if (q == fraction) return 0;
  }
  if (q < end && (*q == 'e' || *q == 'E')) {
    q++;
    if (q < end && (*q == '+' || *q == '-')) q++;
    const uint8_t *exponent = q;
    q = digits(exponent, end);
    if (q == exponent) return 0;
  }
  return q == end ? FLOAT : 0;
}

struct shape {
  uint32_t other, dots;
};

INLINE struct shape shape_of(const uint8_t *p, size_t n, const uint8_t *limit) {
  uint8_t copy[16];
  if (limit - p < 16) {
    memset(copy, 0, sizeof copy);
    memcpy(copy, p, n);
    p = copy;
  }
  uint32_t used = ((uint32_t)1 << n) - 1;
  struct shape s;
#if defined(__x86_64__)
  __m128i x = _mm_loadu_si128((const __m128i *)p);
  __m128i above = _mm_subs_epu8(_mm_sub_epi8(x, _mm_set1_epi8('0')), _mm_set1_epi8(9));
  s.other = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(above, _mm_setzero_si128()));
  s.dots = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(x, _mm_set1_epi8('.')));
#else
  s.other = s.dots = 0;
  for (int i = 0; i < 16; i++) {
    s.other |= (uint32_t)digit(p[i]) << i;
    s.dots |= (uint32_t)(p[i] == '.') << i;
  }
#endif
  s.other = ~s.other & used;
  s.dots &= used;
  return s;
}

INLINE int two(const uint8_t *p) { return (p[0] - '0') * 10 + (p[1] - '0'); }

static int date(const uint8_t *p) {
  static const uint8_t lengths[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
  if (p[4] != '-' || p[7] != '-') return 0;
  int year = two(p) * 100 + two(p + 2), month = two(p + 5), day = two(p + 8);
  int leap = (year % 4 == 0 && year % 100 != 0) || year % 400 == 0;
  return month >= 1 && month <= 12 && day >= 1 &&
         day <= lengths[month - 1] + (month == 2 && leap);
}

INLINE int numeric(const uint8_t *p, size_t n, const uint8_t *limit) {
  size_t sign = *p == '-';
  size_t length = n - sign;
  if (length == 0 || length > 16) return number(p, n);
  struct shape s = shape_of(p + sign, length, limit);
  size_t whole = s.other ? (size_t)__builtin_ctz(s.other) : length;
  if (whole == 0 || (whole > 1 && p[sign] == '0')) return 0;
  if (!s.other) return INT | FLOAT;
  if (s.other == s.dots && (s.other & (s.other - 1)) == 0) return whole + 1 < length ? FLOAT : 0;
  if (n == 10 && s.other == 0x90 && !sign) return date(p) ? DATE : 0;
  return number(p, n);
}

INLINE int classify(const uint8_t *p, size_t n, const uint8_t *limit) {
  if (n == 0) return 0;
  if (digit(*p)) return numeric(p, n, limit);
  switch (*p) {
    case '-':
      return IS("-inf") || IS("-Inf") || IS("-Infinity") ? INFINITE : numeric(p, n, limit);
    case 'T':
    case 't':
      return IS("TRUE") || IS("true") || IS("True") ? BOOL : 0;
    case 'F':
    case 'f':
      return IS("FALSE") || IS("false") || IS("False") ? BOOL : 0;
    case 'N':
      return IS("NaN") ? NOT_A_NUMBER : 0;
    case 'i':
    case 'I':
      return IS("inf") || IS("Inf") || IS("Infinity") ? INFINITE : 0;
    default:
      return 0;
  }
}

struct column {
  uint8_t candidates, present, missing, nan;
  uint32_t unused;
  int64_t infinite;
};

struct tokens {
  const uint8_t *packed;
  size_t length, longest;
};

INLINE size_t token_length(const struct tokens *t, size_t i) {
  uint32_t length;
  memcpy(&length, t->packed + i, sizeof length);
  return length;
}

INLINE int absent(const struct tokens *t, const uint8_t *p, size_t n) {
  if (n > t->longest) return 0;
  for (size_t i = 0; i < t->length; i += 4 + token_length(t, i))
    if (token_length(t, i) == n && memcmp(t->packed + i + 4, p, n) == 0) return 1;
  return 0;
}

struct walk {
  const uint8_t *data, *limit;
  struct column *columns;
  struct tokens tokens;
  size_t width, column, start, record;
  uint64_t inside, ended, closed, returned;
  int regular, ascii;
};

INLINE void observe(struct walk *w, size_t stop) {
  if (w->column >= w->width) {
    w->regular = 0;
    return;
  }
  struct column *c = &w->columns[w->column++];
  if (!c->candidates && c->present && c->missing) return;
  const uint8_t *p = w->data + w->start;
  size_t n = stop - w->start;
  if (n > 0 && *p == '"') {
    p++;
    n -= 2;
  }
  if (absent(&w->tokens, p, n)) {
    c->missing = 1;
    return;
  }
  c->present = 1;
  if (!c->candidates) return;
  int found = classify(p, n, w->limit);
  if (found & NOT_A_NUMBER) {
    c->nan = 1;
    found = FLOAT;
  } else if (found & INFINITE) {
    if (c->infinite < 0) c->infinite = (int64_t)w->record;
    found = FLOAT;
  }
  c->candidates &= (uint8_t)found;
}

INLINE void step(struct walk *w, struct masks m, size_t base, uint64_t valid) {
  uint64_t inside = prefix_xor(m.quotes) ^ w->inside;
  uint64_t ends = (m.separators | m.newlines) & ~inside;
  uint64_t opens = m.quotes & inside;
  uint64_t closes = m.quotes & ~inside;
  uint64_t returns = m.returns & ~inside;
  uint64_t after_end = ends << 1 | w->ended;
  uint64_t after_close = closes << 1 | w->closed;
  uint64_t after_return = returns << 1 | w->returned;
  uint64_t wrong = (opens & ~(after_end | after_close)) |
                   (after_close & ~(ends | opens | returns)) | (after_return & ~m.newlines);
  if (wrong & valid) {
    w->regular = 0;
    return;
  }
  w->inside = (uint64_t)0 - (inside >> 63);
  w->ended = ends >> 63;
  w->closed = closes >> 63;
  w->returned = returns >> 63;
  w->ascii &= m.ascii;
  while (ends) {
    uint64_t bit = ends & (~ends + 1);
    size_t stop = base + (size_t)__builtin_ctzll(ends);
    ends ^= bit;
    if (m.newlines & bit) {
      size_t last = stop > w->start && w->data[stop - 1] == '\r' ? stop - 1 : stop;
      observe(w, last);
      if (w->column != w->width) w->regular = 0;
      w->column = 0;
      w->record = stop + 1;
    } else {
      observe(w, stop);
    }
    w->start = stop + 1;
  }
}

#define WALK(masks_of)                                                             \
  size_t i = 0;                                                                    \
  for (; i + BLOCK <= n && w->regular; i += BLOCK)                                 \
    step(w, masks_of(w->data + i, separator), i, ~(uint64_t)0);                    \
  size_t rest = n - i;                                                             \
  if (w->regular && rest > 0) {                                                    \
    uint8_t tail[BLOCK] = {0};                                                     \
    memcpy(tail, w->data + i, rest);                                               \
    step(w, masks_of(tail, separator), i, ((uint64_t)1 << rest) - 1);              \
    w->returned = tail[rest - 1] == '\r' && !w->inside;                            \
  }

static void walk_base(struct walk *w, size_t n, uint8_t separator) { WALK(masks_base) }

#if defined(__x86_64__)
__attribute__((target("avx2,bmi"))) static void walk_avx2(struct walk *w, size_t n,
                                                          uint8_t separator) {
  WALK(masks_avx2)
}
#endif

static int utf_8(const uint8_t *p, size_t n) {
  const uint8_t *end = p + n;
  while (p < end) {
    if (end - p >= 8 && !(load(p) & 0x8080808080808080u)) {
      p += 8;
      continue;
    }
    uint8_t a = *p++;
    if (a < 0x80) continue;
    int more = a < 0xC2 ? 0 : a < 0xE0 ? 1 : a < 0xF0 ? 2 : a < 0xF5 ? 3 : 0;
    if (more == 0 || end - p < more) return 0;
    uint8_t low = a == 0xE0 ? 0xA0 : a == 0xF0 ? 0x90 : 0x80;
    uint8_t high = a == 0xED ? 0x9F : a == 0xF4 ? 0x8F : 0xBF;
    if (*p < low || *p > high) return 0;
    for (int k = 1; k < more; k++)
      if ((p[k] & 0xC0) != 0x80) return 0;
    p += more;
  }
  return 1;
}

value rupam_tabular_fold(value window, value first, value last, value separator, value packed,
                         value columns) {
  size_t n = (size_t)(Long_val(last) - Long_val(first));
  struct tokens tokens = {(const uint8_t *)String_val(packed), caml_string_length(packed), 0};
  for (size_t i = 0; i < tokens.length; i += 4 + token_length(&tokens, i))
    if (token_length(&tokens, i) > tokens.longest) tokens.longest = token_length(&tokens, i);
  const uint8_t *data = (const uint8_t *)Caml_ba_data_val(window);
  struct walk w = {
      .data = data + Long_val(first),
      .limit = data + Caml_ba_array_val(window)->dim[0],
      .columns = (struct column *)Bytes_val(columns),
      .tokens = tokens,
      .width = caml_string_length(columns) / sizeof(struct column),
      .ended = 1,
      .regular = 1,
      .ascii = 1,
  };
  uint8_t sep = (uint8_t)Int_val(separator);
#if defined(__x86_64__)
  if (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("bmi"))
    walk_avx2(&w, n, sep);
  else
    walk_base(&w, n, sep);
#else
  walk_base(&w, n, sep);
#endif
  if (w.regular && (w.start < n || w.column > 0)) {
    observe(&w, n);
    if (w.column != w.width) w.regular = 0;
  }
  return Val_bool(w.regular && !w.inside && !w.returned && (w.ascii || utf_8(w.data, n)));
}

value rupam_tabular_fold_bytecode(value *arguments, int count) {
  (void)count;
  return rupam_tabular_fold(arguments[0], arguments[1], arguments[2], arguments[3],
                            arguments[4], arguments[5]);
}

#define CENSUS(masks_of)                                                           \
  uintnat newlines = 0, quotes = 0;                                                \
  size_t i = 0;                                                                    \
  for (; i + BLOCK <= n; i += BLOCK) {                                             \
    struct masks m = masks_of(p + i, '\n');                                        \
    newlines += (uintnat)__builtin_popcountll(m.newlines);                         \
    quotes += (uintnat)__builtin_popcountll(m.quotes);                             \
  }                                                                                \
  for (; i < n; i++) {                                                             \
    newlines += p[i] == '\n';                                                      \
    quotes += p[i] == '"';                                                         \
  }                                                                                \
  return newlines * 2 + (quotes & 1);

static uintnat census_base(const uint8_t *p, size_t n) { CENSUS(masks_base) }

#if defined(__x86_64__)
__attribute__((target("avx2,popcnt"))) static uintnat census_avx2(const uint8_t *p, size_t n) {
  CENSUS(masks_avx2)
}
#endif

value rupam_tabular_census(value window, value first, value last) {
  const uint8_t *p = (const uint8_t *)Caml_ba_data_val(window) + Long_val(first);
  size_t n = (size_t)(Long_val(last) - Long_val(first));
#if defined(__x86_64__)
  if (__builtin_cpu_supports("avx2") && __builtin_cpu_supports("popcnt"))
    return Val_long((intnat)census_avx2(p, n));
#endif
  return Val_long((intnat)census_base(p, n));
}

value rupam_parquet_any_nan(value buffer, value position, value count) {
  const uint8_t *p = (const uint8_t *)Caml_ba_data_val(buffer) + Long_val(position);
  size_t n = (size_t)Long_val(count);
  int found = 0;
  for (size_t i = 0; i < n; i++) {
    double x;
    memcpy(&x, p + 8 * i, sizeof x);
    found |= x != x;
  }
  return Val_bool(found);
}
