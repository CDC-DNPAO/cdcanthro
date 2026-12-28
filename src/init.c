// Register the package's compiled routines with R (required by CRAN).
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

extern SEXP C_fast_pnorm(SEXP x, SEXP nthreads);
extern SEXP C_lms_z(SEXP x, SEXP idx, SEXP L, SEXP M, SEXP S, SEXP INV,
                    SEXP log_eps, SEXP nthreads);
extern SEXP C_mod_z(SEXP x, SEXP idx, SEXP M, SEXP SDM2, SEXP SDP2,
                    SEXP nthreads);

static const R_CallMethodDef CallEntries[] = {
  {"C_fast_pnorm", (DL_FUNC) &C_fast_pnorm, 2},
  {"C_lms_z",      (DL_FUNC) &C_lms_z,      8},
  {"C_mod_z",      (DL_FUNC) &C_mod_z,      6},
  {NULL, NULL, 0}
};

void R_init_cdcanthro(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
