## Update

This is an update from 0.6.0 to 0.7.0.

* The package now contains compiled code: a small C++ routine (standard normal
  CDF via std::erfc) registered through init.c, using R's C API directly (no
  Rcpp). It uses OpenMP when available and runs single-threaded otherwise;
  results are identical for any number of threads. The thread count follows
  data.table::getDTthreads(), so it respects OMP_THREAD_LIMIT and the CRAN
  2-thread limit.
* OpenMP is detected by a configure script (POSIX sh; checkbashisms reports
  nothing). It compiles, loads and runs a small OpenMP test program with
  R CMD SHLIB, trying $(SHLIB_OPENMP_CXXFLAGS) first and, on macOS only,
  '-Xclang -fopenmp' with '-lomp' (linking R's bundled libomp.dylib, as
  described at https://mac.r-project.org/openmp/). It writes the flags that
  work into src/Makevars from src/Makevars.in, or none if no test passes.
  The test runs in a temporary folder that configure removes; a cleanup
  script removes src/Makevars and config.log. Windows uses src/Makevars.win
  with $(SHLIB_OPENMP_CXXFLAGS).
* Missing values in a supplied BMI column are now calculated from weight and
  height (cdc_z) or weight and length/height (who_z).
* The WHO LMS reference table was recreated from the current WHO website; the
  largest change in any L, M, or S value is 3.8e-6.
* Warnings about likely mistakes in age units.
* Switched from dataset merges to match() lookups.
* Documentation corrections and additions. 

## Test environments
* local macOS (Apple silicon), R 4.6.2
* win-builder (devtools::check_win_devel())
* macOS builder (devtools::check_mac_release())
* Intel-based macOS (rhub_check())

## R CMD check results
0 errors | 0 warnings | 1 notes
(win-builder notes that there is a configuration script; no notes in other environments)

## Reverse dependencies
essential8
