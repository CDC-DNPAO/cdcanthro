// Register the package's compiled routines with R (required by CRAN).
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

extern SEXP C_fast_pnorm(SEXP x, SEXP nthreads);

static const R_CallMethodDef CallEntries[] = {
  {"C_fast_pnorm", (DL_FUNC) &C_fast_pnorm, 2},
  {NULL, NULL, 0}
};

void R_init_cdcanthro(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
