# Standard normal CDF: a faster drop-in for stats::pnorm(x) with mean 0,
# sd 1 and the lower tail. Computed in C++ as 0.5 * erfc(-x / sqrt(2)).
# Agrees with stats::pnorm() to about 1e-16. NA stays NA.
fast_pnorm <- function(x) {
  .Call(C_fast_pnorm, as.double(x))
}
