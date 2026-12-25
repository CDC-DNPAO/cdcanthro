library(testthat)
library(cdcanthro)

# CRAN allows at most 2 threads
data.table::setDTthreads(2)

test_check("cdcanthro")
