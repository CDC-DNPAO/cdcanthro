# Standard normal CDF: a faster drop-in for stats::pnorm(x) with mean 0,
# sd 1 and the lower tail. Computed in C++ as 0.5 * erfc(-x / sqrt(2)).
# Agrees with stats::pnorm() to about 1e-16. NA stays NA.
#
# nthreads: number of OpenMP threads. Defaults to data.table's setting, so
# setDTthreads() and OMP_THREAD_LIMIT apply here too. Results are identical
# for any number of threads. Without OpenMP support it runs single-threaded.
fast_pnorm <- function(x, nthreads = data.table::getDTthreads()) {
  .Call(C_fast_pnorm, as.double(x), as.integer(nthreads))
}
