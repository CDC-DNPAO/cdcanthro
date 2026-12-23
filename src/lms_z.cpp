// LMS z-scores and modified z-scores, computed directly from the reference
// table through each child's row index, so no n-length copies of the
// reference columns (L, M, S, ...) are made.
//
// For child i with reference row k = idx[i] (1-based, as from match()):
//
//   C_lms_z:  z = ((x / M[k])^L[k] - 1) * INV[k]      if INV is given
//             z = ((x / M[k])^L[k] - 1) / (L[k] * S[k]) if INV is NULL
//             z = log(x / M[k]) / S[k]                  if |L[k]| < log_eps
//
//   C_mod_z:  z = (x - M[k]) / (0.5 * (x < M[k] ? SDM2[k] : SDP2[k]))
//
// The arithmetic is the same, operation for operation, as the R expressions
// these replace in cdc_z() and who_z(), so the results are identical to them.
// The power is R's own R_pow(), the function R's `^` operator calls, rather
// than the C library's pow(): its special cases (NA, x == 1, ...) are those
// of `^`, and on some builds of R (e.g. some Windows toolchains) it does not
// simply call pow(), so this keeps the results identical on every platform.
// R_pow() is pure
// arithmetic (no allocation, no R state), so it is safe in OpenMP threads.
//
// Missing values are not short-cut: a child with no reference row (NA idx)
// gets NA for L, M, S, ... and the same arithmetic is done as in R, so NA and
// NaN come out exactly as they did from the R code (identical() on the
// results is TRUE, NA and NaN included). For C_mod_z, an NA or NaN in
// `x < M` selects NA, as fifelse() does.
//
// An idx outside 1..length(M) is an internal error: it is recorded inside
// the loop and reported after it, because R's error functions must not be
// called from an OpenMP thread.
//
// Multithreaded with OpenMP when available (see fast_pnorm.cpp); each element
// depends only on its own inputs, so results do not depend on thread count.

#include <cmath>
#define R_NO_REMAP
#define R_NO_REMAP_RMATH
#include <R.h>
#include <Rinternals.h>
#include <Rmath.h>      // R_pow()

static void check_ref(SEXP col, R_xlen_t nref, const char *name) {
  if (TYPEOF(col) != REALSXP || XLENGTH(col) != nref)
    Rf_error("internal error: reference column '%s' must be double, length %lld",
             name, (long long) nref);
}

static int get_threads(SEXP nthreads) {
  int nth = Rf_asInteger(nthreads);
  return (nth == NA_INTEGER || nth < 1) ? 1 : nth;
}

extern "C" SEXP C_lms_z(SEXP x, SEXP idx, SEXP L, SEXP M, SEXP S, SEXP INV,
                        SEXP log_eps, SEXP nthreads) {
  const R_xlen_t n = XLENGTH(x);
  if (TYPEOF(x) != REALSXP || TYPEOF(idx) != INTSXP || XLENGTH(idx) != n)
    Rf_error("internal error: x must be double and idx integer, of equal length");
  const R_xlen_t nref = XLENGTH(M);
  check_ref(L, nref, "L"); check_ref(M, nref, "M"); check_ref(S, nref, "S");
  const bool use_inv = !Rf_isNull(INV);
  if (use_inv) check_ref(INV, nref, "INV");

  const double *px = REAL(x), *pl = REAL(L), *pm = REAL(M), *ps = REAL(S);
  const double *pv = use_inv ? REAL(INV) : nullptr;
  const int *pi = INTEGER(idx);
  const double eps = Rf_asReal(log_eps);
  const int nth = get_threads(nthreads);

  SEXP ans = PROTECT(Rf_allocVector(REALSXP, n));
  double *pa = REAL(ans);
  int bad = 0;

#ifdef _OPENMP
  #pragma omp parallel for num_threads(nth) schedule(static) if (n > 10000)
#endif
  for (R_xlen_t i = 0; i < n; i++) {
    const double xi = px[i];
    const int k1 = pi[i];
    double l = NA_REAL, m = NA_REAL, s = NA_REAL, v = NA_REAL;
    if (k1 != NA_INTEGER) {
      if (k1 < 1 || k1 > nref) { bad = 1; pa[i] = NA_REAL; continue; }
      const R_xlen_t k = k1 - 1;
      l = pl[k]; m = pm[k]; s = ps[k];
      if (use_inv) v = pv[k];
    }
    if (std::fabs(l) < eps) {               // false when l is NA
      pa[i] = std::log(xi / m) / s;
    } else if (use_inv) {
      pa[i] = (R_pow(xi / m, l) - 1) * v;
    } else {
      pa[i] = (R_pow(xi / m, l) - 1) / (l * s);
    }
  }

  UNPROTECT(1);
  if (bad) Rf_error("internal error: reference index out of range in C_lms_z");
  return ans;
}

extern "C" SEXP C_mod_z(SEXP x, SEXP idx, SEXP M, SEXP SDM2, SEXP SDP2,
                        SEXP nthreads) {
  const R_xlen_t n = XLENGTH(x);
  if (TYPEOF(x) != REALSXP || TYPEOF(idx) != INTSXP || XLENGTH(idx) != n)
    Rf_error("internal error: x must be double and idx integer, of equal length");
  const R_xlen_t nref = XLENGTH(M);
  check_ref(M, nref, "M"); check_ref(SDM2, nref, "SDM2"); check_ref(SDP2, nref, "SDP2");

  const double *px = REAL(x), *pm = REAL(M), *plo = REAL(SDM2), *phi = REAL(SDP2);
  const int *pi = INTEGER(idx);
  const int nth = get_threads(nthreads);

  SEXP ans = PROTECT(Rf_allocVector(REALSXP, n));
  double *pa = REAL(ans);
  int bad = 0;

#ifdef _OPENMP
  #pragma omp parallel for num_threads(nth) schedule(static) if (n > 10000)
#endif
  for (R_xlen_t i = 0; i < n; i++) {
    const double xi = px[i];
    const int k1 = pi[i];
    double m = NA_REAL, sd = NA_REAL;
    if (k1 != NA_INTEGER) {
      if (k1 < 1 || k1 > nref) { bad = 1; pa[i] = NA_REAL; continue; }
      const R_xlen_t k = k1 - 1;
      m = pm[k];
      // fifelse(x < M, SDM2, SDP2): NA when the test is NA
      if (!ISNAN(xi) && !ISNAN(m)) sd = (xi < m) ? plo[k] : phi[k];
    }
    pa[i] = (xi - m) / (0.5 * sd);
  }

  UNPROTECT(1);
  if (bad) Rf_error("internal error: reference index out of range in C_mod_z");
  return ans;
}
