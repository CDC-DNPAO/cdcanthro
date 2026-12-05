// Standard normal CDF, Phi(x) = 0.5 * erfc(-x / sqrt(2)), for a double vector.
//
// std::erfc() is the C++ standard-library complementary error function. It
// keeps full relative accuracy in the lower tail, where 1 - erf() would not.
// Results agree with stats::pnorm() to about 1e-16 (not always bit for bit).
//
// NA and NaN are passed through unchanged, so NA stays NA (not NaN).
// Uses R's C API directly (no Rcpp), so cdcanthro needs no new dependency.
//
// Multithreaded with OpenMP when the compiler supports it; otherwise the
// pragma is skipped and the loop runs single-threaded. Each element depends
// only on its own input, so results are identical for any number of threads.
// No R API calls are made inside the parallel loop.

#ifdef _OPENMP
#include <omp.h>        // now before the R headers
#endif
#include <cmath>
#define R_NO_REMAP      // turns off R's short macros like `match`
#include <R.h>
#include <Rinternals.h>

extern "C" SEXP C_fast_pnorm(SEXP x, SEXP nthreads) {
  const R_xlen_t n = XLENGTH(x);
  const double *px = REAL(x);
  int nth = Rf_asInteger(nthreads);
  if (nth == NA_INTEGER || nth < 1) nth = 1;

  SEXP ans = PROTECT(Rf_allocVector(REALSXP, n));
  double *pa = REAL(ans);
  const double inv_sqrt2 = 0.70710678118654752440;   // 1 / sqrt(2)

#ifdef _OPENMP
  #pragma omp parallel for num_threads(nth) schedule(static) if (n > 10000)
#endif
  for (R_xlen_t i = 0; i < n; i++) {
    const double xi = px[i];
    pa[i] = ISNAN(xi) ? xi : 0.5 * std::erfc(-xi * inv_sqrt2);
  }

  UNPROTECT(1);
  return ans;
}