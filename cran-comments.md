## Update

This is an update from 0.6.0 to 0.7.0.

* The package now contains compiled code: a small C++ routine (standard normal
  CDF via std::erfc) registered through init.c, using R's C API directly (no
  Rcpp). It uses OpenMP when available, via $(SHLIB_OPENMP_CXXFLAGS) in
  src/Makevars, and runs single-threaded otherwise. The thread count follows
  data.table::getDTthreads(), so it respects OMP_THREAD_LIMIT and the CRAN
  2-thread limit. Results are identical for any number of threads.
* Missing values in a supplied BMI column are now calculated from weight and
  height (cdc_z) or weight and length/height (who_z).
* The WHO LMS reference table was recreated from the current WHO website; the
  largest change in any L, M, or S value is 3.8e-6.
* cdc_z() and who_z() now warn about likely mistakes in age units.
* Documentation corrections and additions, including suggested outlier
  cutpoints for the CDC modified z-scores.

## Test environments
* local macOS (Apple silicon), R 4.6.2
* win-builder (devtools::check_win_devel())
* macOS builder (devtools::check_mac_release())

## R CMD check results
0 errors | 0 warnings | 0 notes

## Reverse dependencies
None
