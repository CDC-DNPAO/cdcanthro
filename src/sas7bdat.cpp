// Compiled code for fread_sas() (R/fread_sas7bdat.R): reading pages of a
// SAS7BDAT file, and decoding the rows on them. fread_xpt() (R/fread_xpt.R)
// uses the same routines for the rows of a SAS transport file.
//
// R reads the file header and the variable metadata, and works out for each
// page that holds rows where its rows start and how many there are. These
// routines do the bulk work:
//
//   C_sas7bdat_pread    reads a block of whole pages from the file into a raw
//                       vector, several threads reading separate parts of it
//                       (macOS and Linux; on Windows R's readBin() is used).
//   C_sas7bdat_decode   decodes the selected variables from every row of a
//                       block of pages: numeric variables and character
//                       variables read as factors in parallel, then other
//                       character variables on R's main thread.
//   C_sas7bdat_levels   makes the strings for a factor's distinct values.
//   C_sas7bdat_text     makes a character variable from its codes.
//   C_sas7bdat_recode   renumbers factor codes once the levels are sorted.
//   C_sas7bdat_inflate  finds the rows of a compressed file on a block of
//                       pages and decompresses them (RLE or RDC), several
//                       threads at once, for C_sas7bdat_decode() to decode.
//
// ---- C_sas7bdat_decode ------------------------------------------------------
//
// Arguments (types are checked; R/fread_sas7bdat.R coerces them):
//   pages       raw: a batch of whole pages, back to back
//   page_size   double: bytes per page
//   page_idx    integer: 0-based index (within `pages`) of each page with rows
//   row_start   integer: byte offset of the first row on that page
//   row_count   integer: number of rows on that page
//   keep        NULL, or logical with one value per row (FALSE = deleted row)
//   row_len     double: bytes per row
//   col_offset  integer: byte offset of each variable within a row
//   col_width   integer: bytes per value (numeric: 1 to 8)
//   col_numeric logical: TRUE for numeric, FALSE for character variables
//   big_endian  how numbers are stored: IEEE, FALSE for little-endian and
//               TRUE for big-endian, or 2L for IBM numbers (transport files)
//   max_rows    double: stop after this many rows (Inf for all)
//   out         list, one vector per variable, made by R for the whole
//               result; rows are written into it. Double for a numeric
//               variable; for a character variable integer, to read it as
//               codes (see Factors and Repeated text), or character, to make
//               an R string for every row
//   out_start   double: number of rows already filled in `out`
//   nthreads    integer: OpenMP threads for numeric variables and factors
//   lev         list, one element per variable: for a factor, a raw vector
//               with room for fmax distinct values of col_width bytes
//   nlev        integer, one per variable: distinct values found so far
//   fmax        integer: most distinct values a factor may have (0: none)
//   seen        list, one element per variable, NULL at first: the distinct
//               values of character variables (see Repeated text)
//
// Returns the number of rows written (a double).
//
// `out` is filled in place, so the batches need not be copied into the
// result afterwards. This is safe only because R creates these vectors
// for this purpose and nothing else refers to them; the routine checks that
// each one has the expected type and length and is not shared (MAYBE_SHARED)
// before writing anything.
//
// Numbers: SAS stores IEEE doubles in the file's byte order, possibly
// truncated to fewer than 8 bytes (the low-order bytes are dropped). The
// bytes are assembled into a 64-bit integer, most significant first, and
// shifted back into place, so the result does not depend on the byte order
// of the machine. Every NaN (SAS's missing values, including .A to .Z) is
// returned as NA. Transport files hold IBM mainframe numbers instead: see
// ibm_number().
//
// Text: trailing blanks and NUL bytes are removed and any other NUL byte
// becomes a blank (an R string cannot hold NUL). Strings that are pure ASCII
// are made as ordinary strings; any other string is marked as "bytes" and
// R converts it from the file's encoding to UTF-8 with iconv() afterwards.
//
// Factors: a character variable whose vector in `out` is integer is read as
// codes, numbered in order of first appearance, without making any strings.
// Its distinct values are kept as raw bytes in lev[[j]] and counted in
// nlev[j]; both are updated in place, so they carry over between batches.
// If a value would be number fmax + 1, the variable is not a factor after
// all: nlev[j] is set to -1, the values found so far go into a table in
// seen[[j]], and this and later batches are decoded as text. No part of the
// file is read twice.
//
// Repeated text: making an R string is slow, because R looks each one up in a
// table shared by the whole session. A value that repeats (a child's ID on
// every visit) needs that only once. So a character variable that is not a
// factor is also read as codes, and its distinct values are kept between
// batches in seen[[j]]; C_sas7bdat_text() makes the character vector at the
// end. Waiting until then also saves time in R's garbage collector, which
// would otherwise look through the unfinished vector again and again.
//   seen[[j]] is list(slots, strings, count). `strings` holds the distinct
//   strings, `count` of them, in order of first appearance; a code is a
//   1-based position in it. `slots` is a hash table (open addressing, a power
//   of 2 in size, at most half full); a slot holds 32 bits of the hash and a
//   code (0 = empty).
// Equal hashes are never taken as equal values: the bytes are always compared.
// It is all ordinary R memory, so nothing leaks when an error jumps out.
// If at least 90% of the values are new after a quarter of the rows (IDs with
// one row each), or there are more than SEEN_MAX of them, the table does not
// pay for itself: out[[j]] is replaced by a character vector, the rows already
// read are filled in, seen[[j]] is set to FALSE, and a string is made for each
// row from then on. The result is the same either way.
//
// Threads: before any decoding, a single pass works out where each page's
// rows go in the output (allowing for deleted rows and max_rows). Each page
// is then decoded by one thread into its own, separate part of the output,
// so threads never write to the same place and the result is identical for
// any number of threads. For factors, each thread instead takes whole
// variables, so no two threads share a table of values. Other character
// variables are not decoded in parallel:
// R strings must be made on R's main thread (R's string table is not
// thread-safe), so character variables follow in a second, serial pass.
//
// Safety: nothing passed in is trusted. Before any byte is read, every page
// index, every block of rows and every variable (offset + width) is checked to
// lie inside `pages`, using 64-bit arithmetic so that a corrupt value cannot
// overflow and slip past a check. A failed check is an R error, and all the
// checks come before the parallel loop, which calls no R functions at all
// (R's error functions must not be called from an OpenMP thread). The loops
// read only bytes inside the ranges that were checked.
//
// No C++ objects with destructors are created, so an R error (which jumps
// out of a function) cannot skip any clean-up.

#include <cstring>
#include <cstdio>
#include <cstdint>
#include <cerrno>
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#ifndef _WIN32
#include <fcntl.h>
#include <unistd.h>
#include <sys/types.h>
#endif

// A numeric value of width w (1 to 8) starting at b.
static inline double sas_number(const unsigned char *b, int w, bool big) {
  uint64_t u = 0;
  if (big) {
    for (int t = 0; t < w; t++) u = (u << 8) | b[t];
  } else {
    for (int t = w - 1; t >= 0; t--) u = (u << 8) | b[t];
  }
  if (w < 8) u <<= 8 * (8 - w);
  double d;
  std::memcpy(&d, &u, sizeof d);
  return ISNAN(d) ? NA_REAL : d;
}

// An IBM hexadecimal floating point number of width w (1 to 8) at b, the low-
// order bytes having been dropped if w < 8. Bit 63 is the sign, the next 7
// bits the exponent e, and the last 56 the fraction m:
//   value = m / 2^56 * 16^(e - 64).
// The fraction has up to 56 bits and a double holds 53, so up to 3 low-order
// bits are dropped, as in the conversion program SAS publishes with the
// format (and in haven). Also as there: a zero fraction with a first byte
// that is not zero is a missing value (".", "_", "A" to "Z"), and all bits
// set (but for the sign) is infinity. Every other value is far inside the
// range of a double (5e-79 to 7e75), so scaling is exact.
static inline double ibm_number(const unsigned char *b, int w) {
  uint64_t u = 0;
  if (w == 8) {                    // (compilers make this one instruction)
    u = (uint64_t) b[0] << 56 | (uint64_t) b[1] << 48 | (uint64_t) b[2] << 40 |
        (uint64_t) b[3] << 32 | (uint64_t) b[4] << 24 | (uint64_t) b[5] << 16 |
        (uint64_t) b[6] << 8 | (uint64_t) b[7];
  } else {
    for (int t = 0; t < w; t++) u = (u << 8) | b[t];
    u <<= 8 * (8 - w);
  }
  uint64_t m = u & 0x00FFFFFFFFFFFFFFULL;
  if (m == 0) return u == 0 ? 0.0 : NA_REAL;
  const bool neg = (u >> 63) != 0;
  if ((u & 0x7FFFFFFFFFFFFFFFULL) == 0x7FFFFFFFFFFFFFFFULL)
    return neg ? R_NegInf : R_PosInf;
  // Keep the first 53 bits. The bits of m above the 53rd (x) say how many are
  // too many: 1xx -> 111, 01x -> 011, 001 -> 001 marks the low bits to drop.
  uint64_t x = m >> 53;
  x |= x >> 1;
  x |= x >> 2;
  m &= ~x;
  // 2^(4 * (e - 64) - 56), made from its bits
  const uint64_t p = (uint64_t) (1023 + 4 * ((int) ((u >> 56) & 0x7F) - 64) - 56) << 52;
  double scale;
  std::memcpy(&scale, &p, sizeof scale);
  const double d = (double) (int64_t) m * scale;
  return neg ? -d : d;
}

static bool host_little_endian(void) {
  const uint16_t one = 1;
  unsigned char c;
  std::memcpy(&c, &one, 1);
  return c == 1;
}

static double scalar_real(SEXP x, const char *name) {
  if (TYPEOF(x) != REALSXP || XLENGTH(x) != 1)
    Rf_error("internal error: '%s' must be a single double", name);
  return REAL(x)[0];
}

static void check_int(SEXP x, R_xlen_t n, const char *name) {
  if (TYPEOF(x) != INTSXP || XLENGTH(x) != n)
    Rf_error("internal error: '%s' must be an integer vector of length %lld",
             name, (long long) n);
}

static int get_threads(SEXP nthreads) {
  int nth = Rf_asInteger(nthreads);
  return (nth == NA_INTEGER || nth < 1) ? 1 : nth;
}

// Hash of the w bytes at b (used to look up a value among a factor's levels).
static inline uint64_t field_hash(const unsigned char *b, int w) {
  uint64_t h = 1469598103934665603ULL, u;
  int t = 0;
  for (; t + 8 <= w; t += 8) {
    std::memcpy(&u, b + t, 8);
    h = (h ^ u) * 0x9E3779B97F4A7C15ULL; h ^= h >> 32;
  }
  if (t < w) {
    u = 0; std::memcpy(&u, b + t, (size_t) (w - t));
    h = (h ^ u) * 0x9E3779B97F4A7C15ULL; h ^= h >> 32;
  }
  return h;
}

// One text field as an R string: see Text, above. buf must hold w bytes.
static SEXP field_string(const unsigned char *b, int w, char *buf) {
  int len = w;
  while (len > 0 && (b[len - 1] == ' ' || b[len - 1] == 0)) len--;
  const char *s = (const char *) b;
  if (len > 0 && std::memchr(s, 0, (size_t) len) != NULL) {
    for (int t = 0; t < len; t++) buf[t] = s[t] ? s[t] : ' ';
    s = buf;
  }
  bool ascii = true;
  for (int t = 0; t < len; t++)
    if (b[t] > 127) { ascii = false; break; }
  return Rf_mkCharLenCE(s, len, ascii ? CE_NATIVE : CE_BYTES);
}

// ---- repeated text (see the notes at the top) -----------------------------

struct seen_slot { uint32_t hash, code; };
static const int64_t SEEN_MAX = (int64_t) 1 << 26;  // most distinct values kept
static const int64_t SEEN_FIRST = 512;              // slots to begin with
static const int CHUNK = 256;                       // rows handled at a time

#if defined(__GNUC__) || defined(__clang__)
#define SB_PREFETCH(p) __builtin_prefetch(p)
#else
#define SB_PREFETCH(p) ((void) 0)
#endif

// Pointers into one table. They stay valid while the table is in `seen`, and
// must be set again (seen_open) after it has grown.
struct seen_view {
  seen_slot *slot;
  uint32_t mask;      // number of slots - 1
  SEXP strings;
  double *count;
};

// A new table with nslot slots and room for nslot / 2 strings.
static SEXP seen_new(int64_t nslot) {
  SEXP a = PROTECT(Rf_allocVector(VECSXP, 3));
  SET_VECTOR_ELT(a, 0, Rf_allocVector(RAWSXP, (R_xlen_t) (nslot * (int64_t) sizeof(seen_slot))));
  std::memset(RAW(VECTOR_ELT(a, 0)), 0, (size_t) nslot * sizeof(seen_slot));
  SET_VECTOR_ELT(a, 1, Rf_allocVector(STRSXP, (R_xlen_t) (nslot / 2)));
  SET_VECTOR_ELT(a, 2, Rf_ScalarReal(0));
  UNPROTECT(1);
  return a;
}

// Check that x is a well-formed table, and point to its parts.
static seen_view seen_open(SEXP x) {
  seen_view v = {NULL, 0, R_NilValue, NULL};
  bool ok = TYPEOF(x) == VECSXP && XLENGTH(x) == 3 &&
    TYPEOF(VECTOR_ELT(x, 0)) == RAWSXP && TYPEOF(VECTOR_ELT(x, 1)) == STRSXP &&
    TYPEOF(VECTOR_ELT(x, 2)) == REALSXP && XLENGTH(VECTOR_ELT(x, 2)) == 1;
  if (ok) {
    const int64_t nb = (int64_t) XLENGTH(VECTOR_ELT(x, 0)),
                  ns = nb / (int64_t) sizeof(seen_slot);
    const double c = REAL(VECTOR_ELT(x, 2))[0];
    ok = ns >= 2 && ns <= 4 * SEEN_MAX && (ns & (ns - 1)) == 0 &&
      ns * (int64_t) sizeof(seen_slot) == nb &&
      (int64_t) XLENGTH(VECTOR_ELT(x, 1)) == ns / 2 &&
      c >= 0 && c <= (double) (ns / 2) && c == (double) (int64_t) c;
    v.slot = (seen_slot *) RAW(VECTOR_ELT(x, 0));
    v.mask = (uint32_t) (ns - 1);
    v.strings = VECTOR_ELT(x, 1);
    v.count = REAL(VECTOR_ELT(x, 2));
  }
  if (!ok) Rf_error("internal error: invalid text table");
  return v;
}

// The code of the len bytes at b (hash h), or 0 if they are not in the table.
// *at is set to the slot where the search ended.
static inline uint32_t seen_find(const seen_view &v, const unsigned char *b,
                                 uint32_t len, uint32_t h, uint32_t *at) {
  uint32_t q = h & v.mask;
  const uint32_t q0 = q;
  while (v.slot[q].code) {
    if (v.slot[q].hash == h) {
      const uint32_t c = v.slot[q].code;
      if ((double) c > *v.count) Rf_error("internal error: invalid text table");
      SEXP z = STRING_ELT(v.strings, (R_xlen_t) c - 1);
      if ((uint64_t) XLENGTH(z) == len && std::memcmp(CHAR(z), b, len) == 0) {
        *at = q;
        return c;
      }
    }
    q = (q + 1) & v.mask;
    if (q == q0) Rf_error("internal error: invalid text table");
  }
  *at = q;
  return 0;
}

static inline uint32_t text_length(const unsigned char *b, int w) {
  while (w > 0 && (b[w - 1] == ' ' || b[w - 1] == 0)) w--;
  return (uint32_t) w;
}

// The code of a field that is not in the table as it stands (len and h: its
// trimmed length and hash): add it, enlarging the table seen[[j]] if needed.
// Returns 0 if the table is full. buf must hold len bytes.
static uint32_t seen_add(SEXP seen, R_xlen_t j, seen_view *v,
                         const unsigned char *b, uint32_t len, uint32_t h,
                         char *buf) {
  uint32_t q;
  if (len > 0 && std::memchr(b, 0, len) != NULL) {
    // NUL bytes inside the text become blanks; look it up in that form.
    for (uint32_t t = 0; t < len; t++) buf[t] = b[t] ? (char) b[t] : ' ';
    b = (const unsigned char *) buf;
    h = (uint32_t) field_hash(b, (int) len);
  }
  const uint32_t c = seen_find(*v, b, len, h, &q);
  if (c) return c;
  const int64_t cnt = (int64_t) *v->count, ns = (int64_t) v->mask + 1;
  if (cnt >= SEEN_MAX) return 0;
  if (2 * (cnt + 1) > ns) {
    SEXP x = PROTECT(seen_new(2 * ns));
    seen_view n = seen_open(x);
    for (int64_t i = 0; i < ns; i++) {
      if (!v->slot[i].code) continue;
      uint32_t s = v->slot[i].hash & n.mask;
      while (n.slot[s].code) s = (s + 1) & n.mask;
      n.slot[s] = v->slot[i];
    }
    for (R_xlen_t i = 0; i < (R_xlen_t) cnt; i++)
      SET_STRING_ELT(n.strings, i, STRING_ELT(v->strings, i));
    *n.count = (double) cnt;
    SET_VECTOR_ELT(seen, j, x);       // now protected by `seen`
    UNPROTECT(1);
    *v = n;
    q = h & v->mask;
    while (v->slot[q].code) q = (q + 1) & v->mask;
  }
  bool ascii = true;
  for (uint32_t t = 0; t < len; t++) if (b[t] > 127) { ascii = false; break; }
  SET_STRING_ELT(v->strings, (R_xlen_t) cnt,
                 Rf_mkCharLenCE((const char *) b, (int) len, ascii ? CE_NATIVE : CE_BYTES));
  v->slot[q].hash = h;
  v->slot[q].code = (uint32_t) cnt + 1;
  *v->count = (double) (cnt + 1);
  return (uint32_t) cnt + 1;
}

// A character vector of length n from the first m codes; the rest is "".
static SEXP codes_to_text(const int *code, int64_t m, R_xlen_t n, SEXP strings,
                          int64_t count) {
  SEXP x = PROTECT(Rf_allocVector(STRSXP, n));
  for (int64_t i = 0; i < m; i++) {
    if (code[i] < 1 || code[i] > count)
      Rf_error("internal error: text code out of range");
    if (i + 16 < m && code[i + 16] >= 1 && code[i + 16] <= count)
      SB_PREFETCH((const char *) STRING_ELT(strings, code[i + 16] - 1));
    SET_STRING_ELT(x, (R_xlen_t) i, STRING_ELT(strings, code[i] - 1));
  }
  UNPROTECT(1);
  return x;
}

// Decode n (at most CHUNK) text fields of w bytes at rows[i] + off into
// out[[j]], from element `at`.
static void text_chunk(const unsigned char **rows, int n, int off, int w,
                       SEXP out, SEXP seen, R_xlen_t j, int64_t at, char *buf) {
  SEXP col = VECTOR_ELT(out, j);
  int i = 0;
  if (TYPEOF(col) == INTSXP) {
    seen_view v = seen_open(VECTOR_ELT(seen, j));
    // Hash every field first, then fetch the memory that will be needed (the
    // slot, then the string it points to), so that the lookups do not each
    // wait for memory. This affects only the speed.
    uint32_t h[CHUNK], len[CHUNK];
    for (int k = 0; k < n; k++) {
      const unsigned char *b = rows[k] + off;
      len[k] = text_length(b, w);
      h[k] = (uint32_t) field_hash(b, (int) len[k]);
      SB_PREFETCH(&v.slot[h[k] & v.mask]);
    }
    for (int k = 0; k < n; k++) {
      const seen_slot s = v.slot[h[k] & v.mask];
      if (s.code && s.hash == h[k] && (double) s.code <= *v.count)
        SB_PREFETCH((const char *) STRING_ELT(v.strings, (R_xlen_t) s.code - 1));
    }
    int *code = INTEGER(col) + at;
    for (; i < n; i++) {
      const unsigned char *b = rows[i] + off;
      uint32_t q, c = seen_find(v, b, len[i], h[i], &q);
      if (!c) c = seen_add(seen, j, &v, b, len[i], h[i], buf);
      if (!c) break;                                   // the table is full
      code[i] = (int) c;
    }
    const int64_t done = at + i;
    const R_xlen_t N = XLENGTH(col);
    if (i == n && !(done >= 20000 && done >= (int64_t) N / 4 && done < (int64_t) N &&
                    *v.count > 0.9 * (double) done)) return;
    // Not worth it: change to one string per row.
    col = codes_to_text(INTEGER(col), done, N, v.strings, (int64_t) *v.count);
    SET_VECTOR_ELT(out, j, col);
    SET_VECTOR_ELT(seen, j, Rf_ScalarLogical(0));
  }
  for (; i < n; i++)
    SET_STRING_ELT(col, (R_xlen_t) (at + i), field_string(rows[i] + off, w, buf));
}

// out[[j]] (j is 1-based), codes for the elements of `strings`, becomes a
// character vector.
extern "C" SEXP C_sas7bdat_text(SEXP out, SEXP j_, SEXP strings) {
  const int j = Rf_asInteger(j_);
  if (TYPEOF(out) != VECSXP || j == NA_INTEGER || j < 1 || j > XLENGTH(out) ||
      TYPEOF(strings) != STRSXP || TYPEOF(VECTOR_ELT(out, j - 1)) != INTSXP)
    Rf_error("internal error: invalid text arguments");
  SEXP col = VECTOR_ELT(out, j - 1);
  SET_VECTOR_ELT(out, j - 1,
                 codes_to_text(INTEGER(col), (int64_t) XLENGTH(col), XLENGTH(col),
                               strings, (int64_t) XLENGTH(strings)));
  return R_NilValue;
}

// Strings for the distinct raw fields in lev (n of them, w bytes each).
extern "C" SEXP C_sas7bdat_levels(SEXP lev, SEXP n_, SEXP w_) {
  const int n = Rf_asInteger(n_), w = Rf_asInteger(w_);
  if (TYPEOF(lev) != RAWSXP || n == NA_INTEGER || w == NA_INTEGER || n < 0 || w < 1 || (int64_t) n * w > (int64_t) XLENGTH(lev))
    Rf_error("internal error: invalid level table");
  char *buf = (char *) R_alloc((size_t) w + 1, 1);
  SEXP a = PROTECT(Rf_allocVector(STRSXP, n));
  for (int i = 0; i < n; i++)
    SET_STRING_ELT(a, i, field_string(RAW(lev) + (int64_t) i * w, w, buf));
  UNPROTECT(1);
  return a;
}

// codes <- map[codes], in place, one thread per column. maps[[j]] is NULL
// for columns that are not factors.
extern "C" SEXP C_sas7bdat_recode(SEXP cols, SEXP maps, SEXP nthreads) {
  const int nth = get_threads(nthreads);
  if (TYPEOF(cols) != VECSXP || TYPEOF(maps) != VECSXP ||
      XLENGTH(maps) != XLENGTH(cols))
    Rf_error("internal error: invalid recode arguments");
  const R_xlen_t nc = XLENGTH(cols);
  int **x = (int **) R_alloc((size_t) nc + 1, sizeof(int *));
  const int **mp = (const int **) R_alloc((size_t) nc + 1, sizeof(int *));
  R_xlen_t *n = (R_xlen_t *) R_alloc((size_t) nc + 1, sizeof(R_xlen_t));
  int *nm = (int *) R_alloc((size_t) nc + 1, sizeof(int));
  for (R_xlen_t j = 0; j < nc; j++) {
    SEXP m = VECTOR_ELT(maps, j), c = VECTOR_ELT(cols, j);
    x[j] = NULL; mp[j] = NULL; n[j] = 0; nm[j] = 0;
    if (Rf_isNull(m)) continue;
    if (TYPEOF(m) != INTSXP || TYPEOF(c) != INTSXP || MAYBE_SHARED(c))
      Rf_error("internal error: invalid recode column");
    x[j] = INTEGER(c); mp[j] = INTEGER(m); n[j] = XLENGTH(c); nm[j] = (int) XLENGTH(m);
  }
  int bad = 0;
#ifdef _OPENMP
  #pragma omp parallel for num_threads(nth) schedule(dynamic) reduction(|:bad) if (nth > 1)
#endif
  for (R_xlen_t j = 0; j < nc; j++) {
    if (!x[j]) continue;
    for (R_xlen_t i = 0; i < n[j]; i++) {
      const int c = x[j][i];
      if (c < 1 || c > nm[j]) { bad = 1; break; }
      x[j][i] = mp[j][c - 1];
    }
  }
  if (bad) Rf_error("internal error: factor code out of range");
  return R_NilValue;
}

extern "C" SEXP C_sas7bdat_decode(SEXP pages, SEXP page_size, SEXP page_idx,
                                  SEXP row_start, SEXP row_count, SEXP keep,
                                  SEXP row_len, SEXP col_offset,
                                  SEXP col_width, SEXP col_numeric,
                                  SEXP big_endian, SEXP max_rows,
                                  SEXP out, SEXP out_start, SEXP nthreads,
                                  SEXP lev, SEXP nlev, SEXP fmax,
                                  SEXP seen) {
  // ---- argument types --------------------------------------------------
  if (TYPEOF(pages) != RAWSXP)
    Rf_error("internal error: 'pages' must be a raw vector");
  const int64_t nbytes = (int64_t) XLENGTH(pages);
  const double ps_d = scalar_real(page_size, "page_size");
  const double rl_d = scalar_real(row_len, "row_len");
  const double mx_d = scalar_real(max_rows, "max_rows");
  if (!(ps_d >= 1 && ps_d <= 1073741824.0) || ps_d != (double) (int64_t) ps_d)
    Rf_error("invalid page size");
  if (!(rl_d >= 1 && rl_d <= ps_d) || rl_d != (double) (int64_t) rl_d)
    Rf_error("invalid row length");
  if (ISNAN(mx_d) || mx_d < 0) Rf_error("invalid max_rows");
  const double os_d = scalar_real(out_start, "out_start");
  if (!(os_d >= 0) || os_d != (double) (int64_t) os_d)
    Rf_error("internal error: invalid out_start");
  const int64_t start = (int64_t) os_d;
  const int64_t ps = (int64_t) ps_d, rl = (int64_t) rl_d;
  const int nth = get_threads(nthreads);

  const R_xlen_t npg = XLENGTH(page_idx);
  check_int(page_idx, npg, "page_idx");
  check_int(row_start, npg, "row_start");
  check_int(row_count, npg, "row_count");
  const R_xlen_t ncol = XLENGTH(col_offset);
  check_int(col_offset, ncol, "col_offset");
  check_int(col_width, ncol, "col_width");
  if (TYPEOF(col_numeric) != LGLSXP || XLENGTH(col_numeric) != ncol)
    Rf_error("internal error: 'col_numeric' must be logical, one per variable");
  const bool ibm = TYPEOF(big_endian) == INTSXP && XLENGTH(big_endian) == 1 &&
    INTEGER(big_endian)[0] == 2;
  if (!ibm && (TYPEOF(big_endian) != LGLSXP || XLENGTH(big_endian) != 1 ||
               LOGICAL(big_endian)[0] == NA_LOGICAL))
    Rf_error("internal error: 'big_endian' must be TRUE or FALSE, or 2L (IBM)");
  const bool big = ibm || LOGICAL(big_endian)[0];

  const int *pidx = INTEGER(page_idx), *pst = INTEGER(row_start),
            *pcnt = INTEGER(row_count), *coff = INTEGER(col_offset),
            *cwid = INTEGER(col_width), *cnum = LOGICAL(col_numeric);

  // ---- every variable must lie inside a row -----------------------------
  int max_chr = 0;
  for (R_xlen_t j = 0; j < ncol; j++) {
    if (coff[j] == NA_INTEGER || cwid[j] == NA_INTEGER || cnum[j] == NA_LOGICAL)
      Rf_error("corrupt file: missing variable offset, width or type");
    if (coff[j] < 0 || cwid[j] < 1 || (int64_t) coff[j] + cwid[j] > rl)
      Rf_error("corrupt file: variable %lld (offset %d, width %d) does not fit "
               "in a row of %lld bytes", (long long) j + 1, coff[j], cwid[j],
               (long long) rl);
    if (cnum[j] && cwid[j] > 8)
      Rf_error("corrupt file: numeric variable %lld has width %d (maximum 8)",
               (long long) j + 1, cwid[j]);
    if (!cnum[j] && cwid[j] > max_chr) max_chr = cwid[j];
  }

  // ---- every block of rows must lie inside its page and the raw vector --
  int64_t total = 0;
  for (R_xlen_t p = 0; p < npg; p++) {
    if (pidx[p] == NA_INTEGER || pst[p] == NA_INTEGER || pcnt[p] == NA_INTEGER ||
        pidx[p] < 0 || pst[p] < 0 || pcnt[p] < 0)
      Rf_error("corrupt file: invalid page layout");
    if ((int64_t) pst[p] + (int64_t) pcnt[p] * rl > ps)
      Rf_error("corrupt file: %d rows of %lld bytes from byte %d do not fit "
               "in a page of %lld bytes", pcnt[p], (long long) rl, pst[p],
               (long long) ps);
    // (the last page may be cut short after its rows, as in fread_xpt())
    if ((int64_t) pidx[p] * ps + pst[p] + (int64_t) pcnt[p] * rl > nbytes)
      Rf_error("internal error: page %d is not in this batch", pidx[p]);
    total += pcnt[p];
  }

  const int *pkeep = NULL;
  if (!Rf_isNull(keep)) {
    if (TYPEOF(keep) != LGLSXP || (int64_t) XLENGTH(keep) != total)
      Rf_error("internal error: 'keep' must be logical, one value per row");
    pkeep = LOGICAL(keep);
  }

  // ---- where each page's rows go ----------------------------------------
  // first_row[p]: rows (deleted ones included) on the pages before page p,
  // i.e. page p's first entry in `keep`; first_out[p]: kept rows before
  // page p, i.e. where page p's first kept row goes in the output.
  int64_t *first_row = (int64_t *) R_alloc((size_t) npg + 1, sizeof(int64_t));
  int64_t *first_out = (int64_t *) R_alloc((size_t) npg + 1, sizeof(int64_t));
  int64_t kept = 0, passed = 0;
  for (R_xlen_t p = 0; p < npg; p++) {
    first_row[p] = passed;
    first_out[p] = kept;
    if (pkeep) {
      for (int i = 0; i < pcnt[p]; i++) {
        const int kv = pkeep[passed + i];
        if (kv == NA_LOGICAL) Rf_error("internal error: NA in 'keep'");
        if (kv) kept++;
      }
    } else {
      kept += pcnt[p];
    }
    passed += pcnt[p];
  }
  const int64_t n_out = (mx_d < (double) kept) ? (int64_t) mx_d : kept;

  // ---- output: R's vectors, filled from row `start` ----------------------
  // num[] and fac[] point into the vectors in `out` (which R keeps alive).
  if (TYPEOF(out) != VECSXP || XLENGTH(out) != ncol)
    Rf_error("internal error: 'out' must be a list with one vector per variable");
  double **num = (double **) R_alloc((size_t) ncol + 1, sizeof(double *));
  int *numj = (int *) R_alloc((size_t) ncol + 1, sizeof(int));
  int *chrj = (int *) R_alloc((size_t) ncol + 1, sizeof(int));
  int n_num = 0, n_chr = 0, n_fac = 0;
  int *facj = (int *) R_alloc((size_t) ncol + 1, sizeof(int));
  int **fac = (int **) R_alloc((size_t) ncol + 1, sizeof(int *));
  unsigned char **levb = (unsigned char **) R_alloc((size_t) ncol + 1, sizeof(unsigned char *));
  int **slot = (int **) R_alloc((size_t) ncol + 1, sizeof(int *));
  const int maxl = Rf_asInteger(fmax);
  if (maxl == NA_INTEGER || maxl < 0 || maxl > 10000 || TYPEOF(lev) != VECSXP ||
      XLENGTH(lev) != ncol || TYPEOF(nlev) != INTSXP || XLENGTH(nlev) != ncol)
    Rf_error("internal error: invalid factor arguments");
  if (TYPEOF(seen) != VECSXP || XLENGTH(seen) != ncol)
    Rf_error("internal error: 'seen' must be a list, one element per variable");
  int *pnl = INTEGER(nlev);
  int nslot = 16;
  while (nslot < 4 * maxl) nslot *= 2;
  for (R_xlen_t j = 0; j < ncol; j++) {
    SEXP col = VECTOR_ELT(out, j);
    const bool isc = !cnum[j] && TYPEOF(col) == INTSXP;   // read as codes
    const bool isf = isc && maxl > 0 && pnl[j] != -1;     // of a factor
    if ((TYPEOF(col) != (cnum[j] ? REALSXP : STRSXP) && !isc) ||
        (int64_t) XLENGTH(col) < start + n_out || MAYBE_SHARED(col))
      Rf_error("internal error: output vector %lld has the wrong type or "
               "length, or is shared", (long long) j + 1);
    num[j] = cnum[j] ? REAL(col) : NULL;
    if (isf) {
      SEXP L = VECTOR_ELT(lev, j);
      if (TYPEOF(L) != RAWSXP || (int64_t) XLENGTH(L) < (int64_t) maxl * cwid[j] ||
          pnl[j] < 0 || pnl[j] > maxl)
        Rf_error("internal error: invalid level table");
      fac[j] = INTEGER(col);
      levb[j] = RAW(L);
      slot[j] = (int *) R_alloc((size_t) nslot, sizeof(int));
      std::memset(slot[j], 0, (size_t) nslot * sizeof(int));
      for (int l = 0; l < pnl[j]; l++) {
        int q = (int) (field_hash(levb[j] + (int64_t) l * cwid[j], cwid[j]) & (uint64_t) (nslot - 1));
        while (slot[j][q]) q = (q + 1) & (nslot - 1);
        slot[j][q] = l + 1;
      }
      facj[n_fac++] = (int) j;
    } else if (cnum[j]) {
      numj[n_num++] = (int) j;
    } else {
      if (isc) {
        // (codes of earlier rows without their table would mean nothing)
        if (Rf_isNull(VECTOR_ELT(seen, j)) && start == 0)
          SET_VECTOR_ELT(seen, j, seen_new(SEEN_FIRST));
        seen_open(VECTOR_ELT(seen, j));                   // check it
      }
      chrj[n_chr++] = (int) j;
    }
  }
  // Scratch space for a string with an embedded NUL. R_alloc() memory is
  // freed by R, also when an error jumps out of this function.
  char *buf = (char *) R_alloc((size_t) max_chr + 1, 1);

  const bool native = !ibm && big != host_little_endian();  // as on this machine
  const unsigned char *base = RAW(pages);

  // ---- numeric variables: pages in parallel ------------------------------
  // No R API calls inside this loop. Each page writes only its own output
  // rows first_out[p] .. first_out[p + 1] - 1 (and none at or past n_out).
  if (n_num > 0) {
#ifdef _OPENMP
    #pragma omp parallel for num_threads(nth) schedule(static) if (n_out > 10000 && nth > 1)
#endif
    for (R_xlen_t p = 0; p < npg; p++) {
      int64_t k = first_out[p], row = first_row[p];
      const unsigned char *r = base + (int64_t) pidx[p] * ps + pst[p];
      for (int i = 0; i < pcnt[p] && k < n_out; i++, row++, r += rl) {
        if (pkeep && !pkeep[row]) continue;
        for (int c = 0; c < n_num; c++) {
          const int j = numj[c];
          const unsigned char *b = r + coff[j];
          double d;
          if (cwid[j] == 8 && native) {
            std::memcpy(&d, b, 8);
            if (ISNAN(d)) d = NA_REAL;
          } else if (ibm) {
            d = ibm_number(b, cwid[j]);
          } else {
            d = sas_number(b, cwid[j], big);
          }
          num[j][start + k] = d;
        }
        k++;
      }
    }
  }

  // ---- text as factor codes: each thread takes a block of variables ------
  // Codes are in order of first appearance; pnl[j] = -1 marks a variable
  // found to have more than maxl distinct values.
  if (n_fac > 0) {
    const int nt = nth < n_fac ? nth : n_fac;
#ifdef _OPENMP
    #pragma omp parallel for num_threads(nt) schedule(static) if (n_out > 10000 && nt > 1)
#endif
    for (int t = 0; t < nt; t++) {
      const int c0 = (int) ((int64_t) n_fac * t / nt), c1 = (int) ((int64_t) n_fac * (t + 1) / nt);
      for (R_xlen_t p = 0; p < npg; p++) {
        for (int c = c0; c < c1; c++) {
          const int j = facj[c], w = cwid[j];
          if (pnl[j] < 0) continue;
          int64_t k = first_out[p], row = first_row[p];
          const unsigned char *b = base + (int64_t) pidx[p] * ps + pst[p] + coff[j];
          int *sl = slot[j], *o = fac[j] + start;
          unsigned char *lb = levb[j];
          for (int i = 0; i < pcnt[p] && k < n_out; i++, row++, b += rl) {
            if (pkeep && !pkeep[row]) continue;
            int q = (int) (field_hash(b, w) & (uint64_t) (nslot - 1));
            while (sl[q] && std::memcmp(lb + (int64_t) (sl[q] - 1) * w, b, (size_t) w) != 0)
              q = (q + 1) & (nslot - 1);
            if (!sl[q]) {
              if (pnl[j] == maxl) { pnl[j] = -1; break; }
              std::memcpy(lb + (int64_t) pnl[j] * w, b, (size_t) w);
              sl[q] = ++pnl[j];
            }
            o[k++] = sl[q];
          }
        }
      }
    }
    // Too many values: put those found so far in a table, renumber the rows
    // already read, and let the text pass below decode this batch.
    for (int c = 0; c < n_fac; c++) {
      const int j = facj[c], w = cwid[j];
      if (pnl[j] >= 0) continue;
      SET_VECTOR_ELT(seen, j, seen_new(SEEN_FIRST));
      seen_view v = seen_open(VECTOR_ELT(seen, j));
      int *map = (int *) R_alloc((size_t) maxl, sizeof(int));
      if (start > 0) for (int l = 0; l < maxl; l++) {
        const unsigned char *b = levb[j] + (int64_t) l * w;
        const uint32_t len = text_length(b, w);
        map[l] = (int) seen_add(seen, j, &v, b, len, (uint32_t) field_hash(b, (int) len), buf);
      }
      for (int64_t i = 0; i < start; i++) {
        const int cd = fac[j][i];
        if (cd < 1 || cd > maxl) Rf_error("internal error: factor code out of range");
        fac[j][i] = map[cd - 1];
      }
      chrj[n_chr++] = j;
    }
  }

  // ---- character variables: serial, on R's main thread -------------------
  // CHUNK rows at a time, one variable after the other.
  if (n_chr > 0) {
    const unsigned char *rows[CHUNK];
    int nr = 0;                          // rows waiting in rows[]
    int64_t k = 0;                       // rows written
    for (R_xlen_t p = 0; p < npg; p++) {
      int64_t row = first_row[p];
      const unsigned char *r = base + (int64_t) pidx[p] * ps + pst[p];
      for (int i = 0; i < pcnt[p] && k + nr < n_out; i++, row++, r += rl) {
        if (pkeep && !pkeep[row]) continue;
        rows[nr++] = r;
        if (nr < CHUNK) continue;
        for (int c = 0; c < n_chr; c++)
          text_chunk(rows, nr, coff[chrj[c]], cwid[chrj[c]], out, seen, chrj[c],
                     start + k, buf);
        k += nr;
        nr = 0;
      }
    }
    if (nr > 0)
      for (int c = 0; c < n_chr; c++)
        text_chunk(rows, nr, coff[chrj[c]], cwid[chrj[c]], out, seen, chrj[c],
                   start + k, buf);
  }

  return Rf_ScalarReal((double) n_out);
}

// ---- C_sas7bdat_pread ---------------------------------------------------------
//
// Reads `nbytes` bytes from `path`, starting at byte `offset`, into a new raw
// vector. With nthreads > 1 and at least 8 MB to read, the block is split
// into equal parts and each thread reads one part with pread(), which reads
// at a given position without moving a shared file position, so the threads
// do not interfere. A file that ends before offset + nbytes is an error
// ("it ends in the middle of a page"), never a partly filled vector.
//
// Arguments: path (character, an absolute path from normalizePath()),
// offset and nbytes (doubles, whole numbers >= 0), nthreads (integer).
//
// No R API calls inside the parallel loop; errors are recorded there and
// reported after it. Each pread() asks for at most 1 GB, because macOS
// refuses single reads of 2 GB or more. Not compiled on Windows, which has
// no pread(); there R/fread_sas7bdat.R reads with readBin().

extern "C" SEXP C_sas7bdat_pread(SEXP path, SEXP offset, SEXP nbytes,
                                 SEXP nthreads) {
#ifdef _WIN32
  (void) path; (void) offset; (void) nbytes; (void) nthreads;
  Rf_error("internal error: C_sas7bdat_pread is not available on Windows");
  return R_NilValue;
#else
  if (TYPEOF(path) != STRSXP || XLENGTH(path) != 1 ||
      STRING_ELT(path, 0) == NA_STRING)
    Rf_error("internal error: 'path' must be a single file name");
  const double off_d = scalar_real(offset, "offset");
  const double n_d = scalar_real(nbytes, "nbytes");
  if (!(off_d >= 0 && off_d <= 4.5e15) || off_d != (double) (int64_t) off_d)
    Rf_error("internal error: invalid offset");
  if (!(n_d >= 0 && n_d <= 4.5e15) || n_d != (double) (int64_t) n_d ||
      n_d > (double) R_XLEN_T_MAX)
    Rf_error("internal error: invalid number of bytes");
  if (sizeof(off_t) < 8 && off_d + n_d > 2147483647.0)
    Rf_error("files over 2 GB cannot be read on this system");
  const int64_t off = (int64_t) off_d, n = (int64_t) n_d;

  const char *fn = R_ExpandFileName(Rf_translateChar(STRING_ELT(path, 0)));
  SEXP ans = PROTECT(Rf_allocVector(RAWSXP, (R_xlen_t) n));
  unsigned char *b = RAW(ans);
  const int fd = open(fn, O_RDONLY);
  if (fd < 0) {
    UNPROTECT(1);
    Rf_error("cannot open '%s'", fn);
  }

  // Threads: one per 8 MB, at most nthreads.
  const int64_t per_thread = (int64_t) 1 << 23;
  int64_t nt64 = n / per_thread;
  const int nth = get_threads(nthreads);
  if (nt64 > nth) nt64 = nth;
  if (nt64 < 1) nt64 = 1;
  const int nt = (int) nt64;
  const int64_t max_call = (int64_t) 1 << 30;     // at most 1 GB per pread()
  int status = 0;                                // 1: read error; 2: end of file

#ifdef _OPENMP
  #pragma omp parallel for num_threads(nt) schedule(static) if (nt > 1)
#endif
  for (int t = 0; t < nt; t++) {
    int64_t a = n * t / nt;
    const int64_t z = n * (t + 1) / nt;
    while (a < z) {
      const int64_t want = (z - a < max_call) ? z - a : max_call;
      const ssize_t got = pread(fd, b + a, (size_t) want, (off_t) (off + a));
      if (got < 0) {
        if (errno == EINTR) continue;
#ifdef _OPENMP
        #pragma omp atomic write
#endif
        status = 1;
        break;
      }
      if (got == 0) {
#ifdef _OPENMP
        #pragma omp atomic write
#endif
        status = 2;
        break;
      }
      a += got;
    }
  }

  close(fd);
  UNPROTECT(1);
  if (status == 2) Rf_error("corrupt file: it ends in the middle of a page");
  if (status == 1) Rf_error("error reading '%s'", fn);
  return ans;
#endif
}

// ---- C_sas7bdat_inflate -------------------------------------------------------
//
// Compressed files (COMPRESS=CHAR, which SAS calls RLE, and COMPRESS=BINARY,
// RDC) keep each row in its own "subheader" on a metadata page, found through
// the page's list of subheader pointers. This routine finds the rows on a
// batch of pages and decompresses them into a block of fixed-length rows,
// which C_sas7bdat_decode() then decodes exactly as it decodes uncompressed
// pages.
//
// The format is not published by SAS. The rules here are those on which the
// three open-source readers consulted agree: ReadStat (used by haven), pandas
// and Parso. Wherever they disagree, or a file contains anything else this
// routine does not recognize, it does not guess: it returns a status code,
// and R reads the whole file with haven::read_sas() instead (or gives an
// error if fallback = FALSE). In particular it hands over:
//   - rows that SAS moved or deleted (pointer codes other than 0, 1 and 4),
//     and pages flagged as holding deleted rows;
//   - data or mix pages in a compressed file;
//   - RLE commands 0x2_ and 0x3_, and 0x4_ with a nonzero low nibble, which
//     the three readers decode differently (none occurs in any test file);
//   - RDC copies whose source overlaps their destination, which the three
//     readers treat in three different ways;
//   - a row that does not decompress to exactly the row length, using all of
//     its compressed bytes;
//   - a subheader that ReadStat and pandas/Parso would classify differently
//     (row or metadata), and metadata found after the rows have begun on a
//     page that also holds rows.
// Pointers that lie outside their page are plain corruption: an R error.
//
// Arguments: pages (raw: whole pages), page_size (double), fmt (integer:
// c(u64, big_endian)), row_len (double), method (integer: 1 RLE, 2 RDC),
// max_rows (double: rows to decompress; rows beyond are only counted and
// checked), started (logical: rows already found in earlier batches),
// rows_per_vpage (integer, see below), nthreads (integer).
//
// Returns list(status, reason, block, n, n_found, started):
//   status   0 if all is well, otherwise > 0 and `reason` says why;
//   block    raw: the n decompressed rows, back to back, padded with zeros to
//            a whole number of "virtual pages" of rows_per_vpage rows each,
//            the shape C_sas7bdat_decode() expects;
//   n_found  rows found on these pages (n of them were decompressed).
//
// Threads: the pointers are read and checked on one thread (they may lead to
// an R error); the rows are then decompressed in parallel, each into its own
// part of `block`, with no R API calls.

static const int INFLATE_FAIL = -1;       // bad data: no valid decoding
static const int INFLATE_UNSURE = -2;     // readers disagree on this command

// SAS's RLE (COMPRESS=CHAR). Commands are a control byte: high nibble the
// command, low nibble part of a length. Returns 0, INFLATE_FAIL or
// INFLATE_UNSURE; 0 only if the output is exactly m bytes and all n input
// bytes were used.
static int sas_rle(const unsigned char *in, int64_t n, unsigned char *out,
                   int64_t m) {
  int64_t i = 0, o = 0;
  while (i < n) {
    const int hi = in[i] >> 4, lo = in[i] & 0x0F;
    i++;
    int64_t copy = 0, fill = 0;
    unsigned char b = 0;
    switch (hi) {
    case 0x0:                                   // copy 64 or more bytes
      if (i >= n) return INFLATE_FAIL;
      copy = (int64_t) in[i++] + 64 + lo * 256;
      break;
    case 0x1:                                   // copy 4160 or more bytes
      if (i >= n) return INFLATE_FAIL;
      copy = (int64_t) in[i++] + 64 + lo * 256 + 4096;
      break;
    case 0x4:                                   // repeat a byte 18+ times
      if (lo != 0) return INFLATE_UNSURE;
      if (n - i < 2) return INFLATE_FAIL;
      fill = (int64_t) in[i] + 18;
      b = in[i + 1];
      i += 2;
      break;
    case 0x5: case 0x6: case 0x7:               // '@', blank or NUL 17+ times
      if (i >= n) return INFLATE_FAIL;
      fill = (int64_t) in[i++] + 17 + lo * 256;
      b = hi == 0x5 ? '@' : hi == 0x6 ? ' ' : 0;
      break;
    case 0x8: case 0x9: case 0xA: case 0xB:     // copy 1 to 64 bytes
      copy = lo + 1 + 16 * (hi - 0x8);
      break;
    case 0xC:                                   // repeat a byte 3+ times
      if (i >= n) return INFLATE_FAIL;
      fill = lo + 3;
      b = in[i++];
      break;
    case 0xD: case 0xE: case 0xF:               // '@', blank or NUL 2+ times
      fill = lo + 2;
      b = hi == 0xD ? '@' : hi == 0xE ? ' ' : 0;
      break;
    default:                                    // 0x2, 0x3: readers disagree
      return INFLATE_UNSURE;
    }
    if (copy) {
      if (copy > n - i || copy > m - o) return INFLATE_FAIL;
      std::memcpy(out + o, in + i, (size_t) copy);
      i += copy;
      o += copy;
    } else {
      if (fill > m - o) return INFLATE_FAIL;
      std::memset(out + o, b, (size_t) fill);
      o += fill;
    }
  }
  return o == m ? 0 : INFLATE_FAIL;
}

// SAS's RDC (COMPRESS=BINARY), Ross Data Compression: a 16-bit control word
// (most significant bit first) says, for each of the next 16 items, whether
// it is a literal byte (0) or a command (1). Same return values as sas_rle().
static int sas_rdc(const unsigned char *in, int64_t n, unsigned char *out,
                   int64_t m) {
  int64_t i = 0, o = 0;
  unsigned int ctrl = 0, mask = 0;
  while (i < n) {
    mask >>= 1;
    if (mask == 0) {
      if (n - i < 2) return INFLATE_FAIL;
      ctrl = ((unsigned int) in[i] << 8) | in[i + 1];
      i += 2;
      mask = 0x8000;
      if (i >= n) return INFLATE_FAIL;          // a control word with no items
    }
    if (!(ctrl & mask)) {                       // literal byte
      if (o >= m) return INFLATE_FAIL;
      out[o++] = in[i++];
      continue;
    }
    const int cmd = in[i] >> 4, cnt = in[i] & 0x0F;
    i++;
    int64_t fill = 0, copy = 0, ofs = 0;
    unsigned char b = 0;
    if (cmd == 0) {                             // short run: 3 to 18
      if (i >= n) return INFLATE_FAIL;
      fill = cnt + 3;
      b = in[i++];
    } else if (cmd == 1) {                      // long run: 19 to 4114
      if (n - i < 2) return INFLATE_FAIL;
      fill = cnt + ((int64_t) in[i] << 4) + 19;
      b = in[i + 1];
      i += 2;
    } else if (cmd == 2) {                      // long copy: 16 to 271
      if (n - i < 2) return INFLATE_FAIL;
      ofs = cnt + 3 + ((int64_t) in[i] << 4);
      copy = (int64_t) in[i + 1] + 16;
      i += 2;
    } else {                                    // short copy: 3 to 15
      if (i >= n) return INFLATE_FAIL;
      ofs = cnt + 3 + ((int64_t) in[i] << 4);
      copy = cmd;
      i++;
    }
    if (fill) {
      if (fill > m - o) return INFLATE_FAIL;
      std::memset(out + o, b, (size_t) fill);
      o += fill;
    } else {
      if (ofs > o) return INFLATE_FAIL;         // before the start of the row
      if (copy > ofs) return INFLATE_UNSURE;    // overlapping copy
      if (copy > m - o) return INFLATE_FAIL;
      std::memcpy(out + o, out + o - ofs, (size_t) copy);
      o += copy;
    }
  }
  return o == m ? 0 : INFLATE_FAIL;
}

static inline uint32_t get_u32(const unsigned char *b, bool big) {
  return big ? ((uint32_t) b[0] << 24 | (uint32_t) b[1] << 16 |
                (uint32_t) b[2] << 8 | b[3])
             : ((uint32_t) b[3] << 24 | (uint32_t) b[2] << 16 |
                (uint32_t) b[1] << 8 | b[0]);
}

static inline uint64_t get_uint(const unsigned char *b, int size, bool big) {
  uint64_t u = 0;
  for (int t = 0; t < size; t++)
    u = (u << 8) | b[big ? t : size - 1 - t];
  return u;
}

// Signatures of metadata subheaders (32-bit forms).
static bool known_sig32(uint32_t s) {
  return s == 0xF7F7F7F7u || s == 0xF6F6F6F6u || s == 0xFFFFFC00u ||
         s == 0xFFFFFBFEu || (s & 0xFFFFFFF8u) == 0xFFFFFFF8u;
}

// Is the subheader at b (len bytes) metadata (1), a row (0), or one that the
// readers would classify differently (-1)? Rule A is the one used by
// fread_sas7bdat.R for metadata (first 4 bytes; on big-endian 64-bit files
// bytes 5 to 8 after FF FF FF FF), as pandas and Parso do; rule B is
// ReadStat's, which on 64-bit files also looks at the other 4 bytes.
static int classify_subheader(const unsigned char *b, int64_t len, bool u64,
                              bool big) {
  const int64_t need = u64 ? 8 : 4;
  if (len < need) return -1;
  const uint32_t s4 = get_u32(b, big);
  if (!u64) return known_sig32(s4) ? 1 : 0;
  bool a, rb;
  if (big) {
    a = s4 == 0xFFFFFFFFu ? known_sig32(get_u32(b + 4, big)) : known_sig32(s4);
    if (s4 == 0xF7F7F7F7u || s4 == 0xF6F6F6F6u) rb = true;
    else if (s4 != 0xFFFFFFFFu) rb = false;
    else rb = known_sig32(get_u32(b + 4, big));
  } else {
    a = known_sig32(s4);
    const uint32_t s4b = get_u32(b + 4, big);
    if ((s4 == 0xF7F7F7F7u || s4 == 0xF6F6F6F6u) && s4b == 0) rb = true;
    else if (s4b != 0xFFFFFFFFu) rb = false;
    else rb = known_sig32(s4);
  }
  return a == rb ? (a ? 1 : 0) : -1;
}

static SEXP inflate_result(int status, const char *reason, SEXP block,
                           double n, double n_found, bool started) {
  const char *nm[] = {"status", "reason", "block", "n", "n_found", "started", ""};
  SEXP res = PROTECT(Rf_mkNamed(VECSXP, nm));
  SET_VECTOR_ELT(res, 0, Rf_ScalarInteger(status));
  SET_VECTOR_ELT(res, 1, Rf_mkString(reason));
  SET_VECTOR_ELT(res, 2, block);
  SET_VECTOR_ELT(res, 3, Rf_ScalarReal(n));
  SET_VECTOR_ELT(res, 4, Rf_ScalarReal(n_found));
  SET_VECTOR_ELT(res, 5, Rf_ScalarLogical(started));
  UNPROTECT(1);
  return res;
}

extern "C" SEXP C_sas7bdat_inflate(SEXP pages, SEXP page_size, SEXP fmt,
                                   SEXP row_len, SEXP method, SEXP max_rows,
                                   SEXP started_, SEXP rows_per_vpage,
                                   SEXP nthreads) {
  if (TYPEOF(pages) != RAWSXP)
    Rf_error("internal error: 'pages' must be a raw vector");
  const double ps_d = scalar_real(page_size, "page_size");
  const double rl_d = scalar_real(row_len, "row_len");
  const double mx_d = scalar_real(max_rows, "max_rows");
  if (!(ps_d >= 1024 && ps_d <= 1073741824.0) || ps_d != (double) (int64_t) ps_d)
    Rf_error("invalid page size");
  if (!(rl_d >= 1 && rl_d <= 16777216.0) || rl_d != (double) (int64_t) rl_d)
    Rf_error("invalid row length");
  if (ISNAN(mx_d) || mx_d < 0) Rf_error("internal error: invalid max_rows");
  check_int(fmt, 2, "fmt");
  const int u64i = INTEGER(fmt)[0], bigi = INTEGER(fmt)[1];
  if ((u64i != 0 && u64i != 1) || (bigi != 0 && bigi != 1))
    Rf_error("internal error: invalid 'fmt'");
  const bool u64 = u64i, big = bigi;
  const int meth = Rf_asInteger(method);
  if (meth != 1 && meth != 2) Rf_error("internal error: invalid method");
  if (TYPEOF(started_) != LGLSXP || XLENGTH(started_) != 1 ||
      LOGICAL(started_)[0] == NA_LOGICAL)
    Rf_error("internal error: invalid 'started'");
  bool started = LOGICAL(started_)[0];
  const int rpv = Rf_asInteger(rows_per_vpage);
  if (rpv == NA_INTEGER || rpv < 1) Rf_error("internal error: invalid rows_per_vpage");
  const int nth = get_threads(nthreads);

  const int64_t ps = (int64_t) ps_d, rl = (int64_t) rl_d;
  const int64_t nbytes = (int64_t) XLENGTH(pages);
  if (nbytes % ps != 0) Rf_error("internal error: 'pages' is not whole pages");
  const int64_t np = nbytes / ps;
  if ((int64_t) rpv * rl > 1073741824) Rf_error("internal error: rows_per_vpage too large");
  const int64_t want = mx_d < 9.0e15 ? (int64_t) mx_d : (int64_t) 9e15;

  const int isz = u64 ? 8 : 4, boff = u64 ? 32 : 16, phdr = boff + 8,
            psz = u64 ? 24 : 12;
  const unsigned char *P = RAW(pages);

  // Room for every subheader of the batch (each pointer takes psz bytes).
  const int64_t cap = np * (ps / psz) + 1;
  const unsigned char **src = (const unsigned char **) R_alloc((size_t) cap, sizeof(*src));
  int64_t *slen = (int64_t *) R_alloc((size_t) cap, sizeof(int64_t));
  unsigned char *scomp = (unsigned char *) R_alloc((size_t) cap, 1);
  int64_t n = 0, n_found = 0;
  char reason[200];

  // ---- pass 1: find and check the rows (one thread) ----------------------
  for (int64_t p = 0; p < np; p++) {
    const unsigned char *pg = P + p * ps;
    const int t = (int) get_uint(pg + boff, 2, big);
    const int bc = (int) get_uint(pg + boff + 2, 2, big);
    const int64_t sc = (int64_t) get_uint(pg + boff + 4, 2, big);
    const int kind = t & 0x0F00;
    if ((t & 0x9000) && kind != 0x0100) continue;     // index and other pages
    if (t & 0x0080)
      return inflate_result(1, "a compressed file with deleted rows",
                            R_NilValue, 0, n_found, started);
    if (kind == 0x0100 && bc == 0) continue;          // empty data page
    if (kind == 0x0100 || kind == 0x0200)
      return inflate_result(2, "a compressed file that also has data or mix pages",
                            R_NilValue, 0, n_found, started);
    if (kind != 0 && kind != 0x0400) {
      std::snprintf(reason, sizeof reason,
                    "a compressed file with an unknown page type (0x%04x)", t);
      return inflate_result(3, reason, R_NilValue, 0, n_found, started);
    }
    if (phdr + sc * psz > ps)
      Rf_error("corrupt file: too many subheaders on a page");
    int64_t page_rows = 0;
    bool late_meta = false;
    for (int64_t k = 0; k < sc; k++) {
      const unsigned char *q = pg + phdr + k * psz;
      const uint64_t off = get_uint(q, isz, big), len = get_uint(q + isz, isz, big);
      const int comp = q[2 * isz], type = q[2 * isz + 1];
      if (len == 0 || comp == 1) continue;            // empty or truncated
      if (comp != 0 && comp != 4) {
        std::snprintf(reason, sizeof reason,
                      "a compressed file with rows that were moved, deleted "
                      "or stored in an unknown way (code %d)", comp);
        return inflate_result(4, reason, R_NilValue, 0, n_found, started);
      }
      if (off < (uint64_t) phdr || off > (uint64_t) ps || len > (uint64_t) ps - off)
        Rf_error("corrupt file: subheader outside page");
      const unsigned char *s = pg + off;
      if (comp == 0) {
        const int cl = classify_subheader(s, (int64_t) len, u64, big);
        if (cl < 0 || (cl == 0 && type != 1) || (cl == 1 && type > 1))
          return inflate_result(6, "a compressed file with a subheader that could "
                                "be either a row or metadata", R_NilValue, 0,
                                n_found, started);
        if (cl == 1) {                                // metadata
          if (started) late_meta = true;
          continue;
        }
        if ((int64_t) len != rl)
          return inflate_result(7, "a compressed file with an uncompressed row "
                                "of the wrong length", R_NilValue, 0, n_found,
                                started);
      } else if (type != 1) {
        return inflate_result(6, "a compressed file with a compressed row of "
                              "an unknown type", R_NilValue, 0, n_found, started);
      }
      if (late_meta)
        return inflate_result(5, "a compressed file with metadata among its rows",
                              R_NilValue, 0, n_found, started);
      started = true;
      page_rows++;
      n_found++;
      if (n < want) {
        src[n] = s;
        slen[n] = (int64_t) len;
        scomp[n] = (unsigned char) comp;
        n++;
      }
    }
    if (late_meta && page_rows > 0)
      return inflate_result(5, "a compressed file with metadata among its rows",
                            R_NilValue, 0, n_found, started);
  }

  // ---- pass 2: decompress, rows in parallel ------------------------------
  const int64_t nv = (n + rpv - 1) / rpv;
  const int64_t total = nv * rpv * rl;
  if ((double) total > (double) R_XLEN_T_MAX)
    Rf_error("a batch of decompressed rows is too large; use a smaller 'batch_mb'");
  SEXP block = PROTECT(Rf_allocVector(RAWSXP, (R_xlen_t) total));
  unsigned char *ob = RAW(block);
  if (total > n * rl) std::memset(ob + n * rl, 0, (size_t) (total - n * rl));
  int64_t bad_row = -1;
  int bad_code = 0;
#ifdef _OPENMP
  #pragma omp parallel for num_threads(nth) schedule(dynamic, 512) if (n > 2000 && nth > 1)
#endif
  for (int64_t i = 0; i < n; i++) {
    unsigned char *o = ob + i * rl;
    int r = 0;
    if (scomp[i] == 0) std::memcpy(o, src[i], (size_t) rl);
    else if (meth == 1) r = sas_rle(src[i], slen[i], o, rl);
    else r = sas_rdc(src[i], slen[i], o, rl);
    if (r != 0) {
#ifdef _OPENMP
      #pragma omp critical(sas7bdat_inflate_bad)
#endif
      {
        if (bad_row < 0 || i < bad_row) { bad_row = i; bad_code = r; }
      }
    }
  }
  if (bad_row >= 0) {
    std::snprintf(reason, sizeof reason,
                  bad_code == INFLATE_UNSURE
                    ? "a compressed file using a compression code that "
                      "fread_sas() does not decode (in row %lld of this batch)"
                    : "a compressed file in which row %lld of this batch did "
                      "not decompress to the expected length",
                  (long long) bad_row + 1);
    UNPROTECT(1);
    return inflate_result(bad_code == INFLATE_UNSURE ? 9 : 8, reason,
                          R_NilValue, 0, n_found, started);
  }
  SEXP res = inflate_result(0, "", block, (double) n, (double) n_found, started);
  UNPROTECT(1);
  return res;
}
