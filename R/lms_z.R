# LMS z-scores and modified z-scores computed in C (src/lms_z.cpp) directly
# from a reference table, through each child's row index from
# ref_match_lookup() (utils-anthro.R). Used by cdc_z() and who_z().
#
# Doing this in C avoids making an n-length copy of each reference column
# (what rc() returns) and runs the power function multithreaded. The C code
# repeats the R arithmetic operation for operation and uses R's own R_pow(),
# so the results are identical to the R expressions in the comments below.
#
# idx      each child's row of `ref` (1-based; NA = no reference row)
# ref      reference table; l, m, s, inv, sdm2, sdp2 are its column names
# nthreads OpenMP threads; data.table's setting, as for fast_pnorm()

# z = ((x / M)^L - 1) * INV          when `inv` is given (cdc_z)
# z = ((x / M)^L - 1) / (L * S)      when `inv` is NULL  (who_z)
# z = log(x / M) / S                 where |L| < log_eps (default: never)
lms_z <- function(x, idx, ref, l, m, s, inv = NULL, log_eps = 0,
                  nthreads = data.table::getDTthreads()) {
  .Call(C_lms_z, as.double(x), as.integer(idx),
        ref[[l]], ref[[m]], ref[[s]],
        if (is.null(inv)) NULL else ref[[inv]],
        as.double(log_eps), as.integer(nthreads))
}

# z = (x - M) / (0.5 * fifelse(x < M, SDM2, SDP2))
mod_z <- function(x, idx, ref, m, sdm2, sdp2,
                  nthreads = data.table::getDTthreads()) {
  .Call(C_mod_z, as.double(x), as.integer(idx),
        ref[[m]], ref[[sdm2]], ref[[sdp2]], as.integer(nthreads))
}
