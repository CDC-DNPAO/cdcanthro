# Tests for fread_sas() and sas7bdat_vars().
#
# 1. Files made by SAS (fixtures/sas7bdat, from the pandas test suite; see the
#    README there), compared with pandas' expected values: every combination
#    of 32/64-bit and little/big-endian, truncated numerics, dates, deleted
#    rows, zero rows and a compressed file.
# 2. The example file in inst/extdata (written by haven), compared with the
#    NHanes rows it was made from, plus cols, n_max and batch size.
# 3. Arguments, and files damaged in targeted ways: each must give an R
#    error, not a crash or a wrong result.
# 4. The C++ routine called directly: its own checks must stop bad input
#    even if the R code had a bug.
# 5. Random damage ("fuzzing"): many randomly corrupted files, read in a
#    separate R process, so that a crash would show up as a test failure.
# 6. Agreement with haven::read_sas(), when haven is installed.
# 7. Threads: identical results for any number of threads and for both ways
#    of reading pages (C's pread() and R's readBin()).
# 8. Factors (factor_max): the same as reading text and converting it.

sas_fixture <- function(f) test_path("fixtures", "sas7bdat", f)
example_file <- function() system.file("extdata", "nhanes_sample.sas7bdat",
                                       package = "cdcanthro")

# Copy `src` to a temporary file and overwrite bytes at 0-based offset `at`.
# `expect` (optional) are the bytes that must be there before the change, so
# a test cannot silently patch the wrong place.
patch_file <- function(src, at, bytes, expect = NULL) {
  f <- tempfile(fileext = ".sas7bdat")
  stopifnot(file.copy(src, f))
  con <- file(f, "r+b")
  on.exit(close(con))
  if (!is.null(expect)) {
    seek(con, at)
    stopifnot(identical(readBin(con, "raw", length(expect)), expect))
  }
  seek(con, at, rw = "write")
  writeBin(bytes, con)
  f
}
le_bytes <- function(x, size) writeBin(as.integer(x), raw(), size = size,
                                       endian = "little")

# Expected values for test1/7/10/13: pandas' CSV. Numeric columns are
# compared with dates left as SAS day counts (dates = FALSE).
expected_test1 <- function() {
  x <- utils::read.csv(sas_fixture("test_sas7bdat_1.csv"),
                       colClasses = "character", na.strings = NULL)
  num <- vapply(x, function(v) !anyNA(suppressWarnings(as.numeric(v[v != ""]))), NA)
  x[num] <- lapply(x[num], function(v) as.numeric(ifelse(v == "", NA, v)))
  x
}

# ---- 1. files made by SAS ------------------------------------------------

test_that("32/64-bit, little/big-endian files give pandas' expected values", {
  e <- expected_test1()
  for (f in c("test1", "test7", "test10", "test13")) {
    x <- fread_sas(sas_fixture(paste0(f, ".sas7bdat")), dates = FALSE,
                   labels = FALSE)
    expect_s3_class(x, "data.table")
    expect_identical(dim(x), c(10L, 100L), label = f)
    expect_identical(names(x), names(e), label = f)
    expect_identical(as.list(x), as.list(e), label = f)
  }
})

test_that("variables stored in 3 or 4 bytes are decoded", {
  a <- fread_sas(sas_fixture("airline.sas7bdat"))
  e <- utils::read.csv(sas_fixture("airline.csv"))
  expect_identical(sas7bdat_vars(sas_fixture("airline.sas7bdat"))$width,
                   c(4L, 8L, 8L, 8L, 8L, 8L))
  expect_identical(as.vector(a$YEAR), round(e$YEAR))  # 4-byte variable: years
  for (v in c("Y", "W", "R", "L", "K"))
    expect_equal(a[[v]], e[[v]], tolerance = 1e-10, ignore_attr = TRUE)

  cars <- fread_sas(sas_fixture("cars.sas7bdat"))
  expect_identical(sas7bdat_vars(sas_fixture("cars.sas7bdat"))$width,
                   c(8L, 3L, 8L, 4L))
  expect_identical(dim(cars), c(392L, 4L))
  expect_identical(unname(unlist(cars[1:3, ])),
                   c(18, 15, 18, 8, 8, 8, 307, 350, 318, 3504, 3693, 3436))
  expect_identical(attr(cars$CYL, "label"), "number of cylinders")
})

test_that("date and datetime formats become Date and POSIXct", {
  x <- fread_sas(sas_fixture("datetime.sas7bdat"))
  e <- utils::read.csv(sas_fixture("datetime.csv"))
  expect_s3_class(x$Date1, "Date")                    # YYMMDD format
  expect_s3_class(x$Date2, "Date")                    # DATE format
  expect_s3_class(x$DateTime, "POSIXct")              # DATETIME format
  expect_identical(attr(x$DateTime, "tzone"), "UTC")
  expect_identical(format(x$Date1), e$Date1)
  expect_identical(format(x$Date2), e$Date2)
  expect_identical(format(x$DateTime, "%Y-%m-%d %H:%M:%S"), e$DateTime)
  hi <- as.POSIXct(e$DateTimeHi, tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
  expect_equal(as.numeric(x$DateTimeHi), as.numeric(hi), tolerance = 1e-12)
  expect_type(x$Taiw, "double")                       # MINGUO: left numeric
  # dates = FALSE keeps SAS's day and second counts (from 1960-01-01)
  y <- fread_sas(sas_fixture("datetime.sas7bdat"), dates = FALSE)
  expect_identical(y$Date1, as.numeric(x$Date1) + 3653)
  expect_identical(y$DateTime, as.numeric(x$DateTime) + 315619200)
})

test_that("rows marked deleted are dropped", {
  f <- sas_fixture("load_log.sas7bdat")
  x <- fread_sas(f)
  expect_identical(nrow(x), 2088L)                    # 2,097 rows, 9 deleted
  expect_identical(attr(sas7bdat_vars(f), "rows"), 2088)
  expect_false(anyNA(x$operationDateTime))
  # the same rows, whatever the batch size
  expect_identical(fread_sas(f, batch_mb = 0.01), x)
})

test_that("a file with variables but no rows", {
  x <- fread_sas(sas_fixture("zero_rows.sas7bdat"))
  expect_s3_class(x, "data.table")
  expect_identical(nrow(x), 0L)
  expect_identical(ncol(x), 2L)
})

test_that("compressed files are detected and handed to haven", {
  f <- sas_fixture("test2.sas7bdat")
  expect_error(fread_sas(f, fallback = FALSE), "compressed")
  expect_identical(attr(sas7bdat_vars(f), "unsupported"),
                   "compressed (COMPRESS=CHAR or BINARY)")
  skip_if_not_installed("haven")
  expect_message(x <- fread_sas(f), "reading it with haven")
  ref <- fread_sas(sas_fixture("test1.sas7bdat"))
  expect_equal(as.data.frame(x), as.data.frame(ref), ignore_attr = TRUE)
  expect_message(y <- fread_sas(f, cols = c("Column3", "Column1")),
                 "reading it with haven")
  expect_equal(as.data.frame(y), as.data.frame(ref[, c("Column3", "Column1")]),
               ignore_attr = TRUE)
  expect_error(suppressMessages(fread_sas(f, cols = "nope")), "not in file")
})

test_that("SAS names that are not syntactic in R get a leading '.'", {
  f <- sas_fixture("names.sas7bdat")
  sas <- c("_TYPE_", "_FREQ_", "if", "NA", "TRUE", "wt", "in", "NA_real_", "If")
  r   <- c("._TYPE_", "._FREQ_", ".if", ".NA", ".TRUE", "wt", ".in",
           ".NA_real_", "If")
  x <- fread_sas(f)
  expect_identical(names(x), r)
  expect_identical(make.names(names(x)), names(x))   # all syntactic now
  expect_identical(sas7bdat_vars(f)$name, sas)       # names as stored
  expect_identical(x$.if, c(1.5, 2.5, NA))
  expect_identical(x$.NA, c("a", "b", ""))
  expect_identical(x$If, c(4, 5, 6))                 # "If" is not reserved
  # cols takes SAS names, R names or a mix; the result has the R names
  want <- x[, c(".if", "._TYPE_", "wt")]
  expect_identical(fread_sas(f, cols = c("if", "_TYPE_", "wt")), want)
  expect_identical(fread_sas(f, cols = c(".if", "._TYPE_", "wt")), want)
  expect_identical(fread_sas(f, cols = c("if", "._TYPE_", "wt")), want)
  expect_error(fread_sas(f, cols = c("if", ".if")), "same variable twice")
  expect_error(fread_sas(f, cols = c("._x", "nope")), "not in file: ._x, nope")
  # the rule itself, including every reserved word
  expect_identical(cdcanthro:::sb_r_names(c("_a", "a_", "else", "Else", "NaN", "x")),
                   c("._a", "a_", ".else", "Else", ".NaN", "x"))
  rw <- cdcanthro:::sb_r_names(cdcanthro:::sb_reserved)
  expect_identical(make.names(rw), rw)
})

# ---- 2. the example file -----------------------------------------------

test_that("the example file matches the NHanes rows it was made from", {
  x <- fread_sas(example_file())
  d <- as.data.frame(NHanes)[1:500, c("seqn", "sex", "agemos", "agedays",
                                      "wt", "ht", "bmi")]
  expect_identical(names(x), names(d))
  for (v in names(d))
    expect_identical(as.vector(x[[v]]), as.numeric(d[[v]]), label = v)
  expect_identical(attr(x$wt, "label"), "Weight (kg)")
  expect_null(attr(fread_sas(example_file(), labels = FALSE)$wt, "label"))

  v <- sas7bdat_vars(example_file())
  expect_identical(v$name, names(d))
  expect_identical(unique(v$type), "double")
  expect_identical(attr(v, "rows"), 500)
})

test_that("cols, n_max and batch size", {
  f <- example_file()
  all <- fread_sas(f)
  expect_identical(fread_sas(f, cols = c("wt", "seqn")), all[, c("wt", "seqn")])
  expect_identical(fread_sas(f, n_max = 123), all[1:123])
  expect_identical(nrow(fread_sas(f, n_max = 0)), 0L)
  expect_identical(fread_sas(f, n_max = 1e9), all)
  # one page (72 rows) per batch, so 7 batches
  expect_identical(fread_sas(f, batch_mb = 0.001), all)
  expect_identical(fread_sas(f, batch_mb = 0.001, n_max = 100), all[1:100])
  expect_identical(ncol(fread_sas(f, cols = character(0))), 0L)
})

# ---- 3. arguments and damaged files --------------------------------------

test_that("bad arguments give clear errors", {
  f <- example_file()
  expect_error(fread_sas(c(f, f)), "single file path")
  expect_error(fread_sas(NA_character_), "single file path")
  expect_error(fread_sas(tempfile()), "file not found")
  expect_error(fread_sas(tempdir()), "file not found")
  expect_error(fread_sas(f, cols = c("wt", "nope")), "not in file: nope")
  expect_error(fread_sas(f, cols = c("wt", "wt")), "distinct")
  expect_error(fread_sas(f, n_max = -1), "n_max")
  expect_error(fread_sas(f, n_max = NA), "n_max")
  expect_error(fread_sas(f, dates = NA), "dates")
  expect_error(fread_sas(f, batch_mb = 0), "batch_mb")
  expect_error(fread_sas(f, nthreads = 0), "nthreads")
  expect_error(fread_sas(f, nthreads = NA), "nthreads")
  expect_error(fread_sas(f, nthreads = 1:2), "nthreads")
  expect_error(fread_sas(f, factor_max = -1), "factor_max")
  expect_error(fread_sas(f, factor_max = NA), "factor_max")
  expect_error(fread_sas(f, factor_max = 10001), "factor_max")
  expect_error(fread_sas(f, factor_max = TRUE), "factor_max")
  csv <- sas_fixture("airline.csv")
  expect_error(fread_sas(csv), "not a SAS data file")
  empty <- tempfile(); file.create(empty)
  expect_error(fread_sas(empty), "not a SAS data file")
})

test_that("damaged files give 'corrupt file' errors", {
  f <- example_file()
  # header page size (offset 200): 4096 -> 7
  g <- patch_file(f, 200, le_bytes(7, 4), expect = le_bytes(4096, 4))
  expect_error(fread_sas(g), "corrupt file: invalid page size")
  # row count in the row size subheader (page 0 + 3288 + 48): 500 -> 10^9
  g <- patch_file(f, 8192 + 3288 + 48, le_bytes(1e9, 4), expect = le_bytes(500, 4))
  expect_error(fread_sas(g), "corrupt file: the header claims")
  # offset of the first variable (column attributes, page 0 + 2860 + 16): 0 -> 60
  g <- patch_file(f, 8192 + 2860 + 16, le_bytes(60, 4), expect = le_bytes(0, 4))
  expect_error(fread_sas(g), "corrupt file: a variable lies outside the row")
  # width of the first variable: 8 -> 9 (numeric wider than 8 bytes)
  g <- patch_file(f, 8192 + 2860 + 24, le_bytes(9, 4), expect = le_bytes(8, 4))
  expect_error(fread_sas(g), "corrupt file")
  # rows on the first data page (page 1 + 34): 72 -> 5000
  g <- patch_file(f, 8192 + 4096 + 34, le_bytes(5000, 2), expect = le_bytes(72, 2))
  expect_error(fread_sas(g), "corrupt file: a page claims more rows")
  # rows on the first data page: 72 -> 0 (rows go missing)
  g <- patch_file(f, 8192 + 4096 + 34, le_bytes(0, 2), expect = le_bytes(72, 2))
  expect_error(fread_sas(g), "corrupt file: found 428 rows")
  # subheader pointer offset (page 0, pointer 1): points past the page
  g <- patch_file(f, 8192 + 40, le_bytes(4090, 4), expect = le_bytes(3288, 4))
  expect_error(fread_sas(g), "corrupt file: subheader outside page")
  # offset + length past 2^31 (once made R's integer arithmetic give NA)
  g <- patch_file(f, 8192 + 40, le_bytes(2147483632, 4), expect = le_bytes(3288, 4))
  expect_error(fread_sas(g), "corrupt file: subheader outside page")
  # file cut off after the metadata page, and inside the header
  bytes <- readBin(f, "raw", file.size(f))
  g <- tempfile(); writeBin(bytes[1:(8192 + 4096)], g)
  expect_error(fread_sas(g), "corrupt file")
  g <- tempfile(); writeBin(bytes[1:2000], g)
  expect_error(fread_sas(g), "corrupt file")
})

# ---- 4. the C++ routine's own checks --------------------------------------

# Call the decoder directly on hand-made pages. Defaults: one 64-byte page
# with rows from byte 16, 3 rows of 16 bytes, one 8-byte numeric variable.
decode <- function(pages = as.raw(seq_len(64) %% 251), page_size = 64,
                   page_idx = 0L, row_start = 16L, row_count = 3L,
                   keep = NULL, row_len = 16, offset = 0L, width = 8L,
                   numeric = TRUE, big = FALSE, max_rows = Inf, out = NULL,
                   out_start = 0, nthreads = 1L,
                   lev = vector("list", length(offset)),
                   nlev = integer(length(offset)), fmax = 0L) {
  if (is.null(out)) {
    n <- if (is.null(keep)) sum(row_count) else sum(keep, na.rm = TRUE)
    out <- lapply(numeric, function(x) if (isFALSE(x)) character(n) else numeric(n))
  }
  n <- .Call(cdcanthro:::C_sas7bdat_decode, pages, page_size, page_idx,
             row_start, row_count, keep, row_len, offset, width, numeric,
             big, max_rows, out, out_start, nthreads,
             lev, nlev, fmax)
  list(n = n, out = out)
}

test_that("the decoder rejects every out-of-range request", {
  expect_silent(decode())
  expect_error(decode(page_idx = 1L), "not in this batch")          # 2nd page
  expect_error(decode(page_idx = -1L), "invalid page layout")
  expect_error(decode(page_idx = NA_integer_), "invalid page layout")
  expect_error(decode(row_count = 4L), "do not fit")                # 16 + 64 > 64
  expect_error(decode(row_start = 40L), "do not fit")
  expect_error(decode(row_count = -1L, out = list(numeric(3))),
               "invalid page layout")
  expect_error(decode(offset = 9L), "does not fit in a row")        # 9 + 8 > 16
  expect_error(decode(offset = -1L), "does not fit in a row")
  expect_error(decode(width = 9L, row_len = 32, row_count = 1L), "maximum 8")
  expect_error(decode(width = 0L), "does not fit in a row")
  expect_error(decode(row_len = 0), "invalid row length")
  expect_error(decode(row_len = 65), "invalid row length")
  expect_error(decode(page_size = 0), "invalid page size")
  expect_error(decode(page_size = 64.5), "invalid page size")
  expect_error(decode(max_rows = -1), "invalid max_rows")
  expect_error(decode(keep = c(TRUE, NA, TRUE)), "NA in 'keep'")
  expect_error(decode(keep = c(TRUE, TRUE)), "one value per row")
  expect_error(decode(pages = 1:64), "must be a raw vector")
  expect_error(decode(page_idx = 0), "must be an integer vector")
  expect_error(decode(numeric = NA, out = list(numeric(3))), "missing variable")
  expect_error(decode(big = NA), "TRUE or FALSE")
})

test_that("the decoder only writes into suitable, unshared vectors", {
  expect_error(decode(out = list(numeric(2))), "wrong type or length")
  expect_error(decode(out = list(character(3))), "wrong type or length")
  expect_error(decode(out = list(numeric(3)), out_start = 1), "wrong type or length")
  expect_error(decode(out = list()), "one vector per variable")
  shared <- numeric(3)
  out <- list(shared)                         # `shared` and out[[1]]: 2 refs
  expect_error(decode(out = out), "is shared")
  expect_identical(shared, numeric(3))        # untouched
})

test_that("the decoder decodes numbers in either byte order and any width", {
  vals <- c(1.5, -2.25, pi, NA, 1e300, -0, 123456789.123)
  for (big in c(FALSE, TRUE)) {
    e <- if (big) "big" else "little"
    rows <- writeBin(vals, raw(), size = 8, endian = e)
    r <- decode(pages = rows, page_size = 56, row_start = 0L, row_count = 7L,
                row_len = 8, big = big)
    expect_identical(r$n, 7)
    expect_identical(r$out[[1]], vals)
    # truncated to w bytes: SAS keeps the most significant bytes
    for (w in 3:7) {
      keep_bytes <- if (big) seq_len(w) else (9 - w):8
      tr <- unlist(lapply(seq_along(vals), function(i) {
        b <- writeBin(vals[i], raw(), size = 8, endian = e)
        b[keep_bytes]
      }))
      want <- vapply(seq_along(vals), function(i) {
        b <- writeBin(vals[i], raw(), size = 8, endian = "big")
        readBin(c(b[seq_len(w)], raw(8 - w)), "double", size = 8, endian = "big")
      }, numeric(1))
      want[is.na(want)] <- NA_real_
      r <- decode(pages = tr, page_size = 7 * w, row_start = 0L, row_count = 7L,
                  row_len = as.double(w), width = as.integer(w), big = big)
      expect_identical(r$out[[1]], want, label = paste(e, w))
    }
  }
  # every NaN pattern (SAS missing values .A, .B, ...) becomes NA
  nan <- as.raw(c(0, 0, 0, 0, 0, 0xfe, 0xff, 0xff))      # little-endian NaN
  r <- decode(pages = c(nan, nan), page_size = 16, row_start = 0L,
              row_count = 2L, row_len = 8)
  expect_identical(r$out[[1]], c(NA_real_, NA_real_))
})

test_that("the decoder trims text, handles NUL bytes and marks non-ASCII", {
  b <- function(...) as.raw(c(...))
  rows <- c(charToRaw("abc     "),                         # trailing blanks
            charToRaw("        "),                         # all blank
            charToRaw("a"), b(0), charToRaw("b "), b(0, 0, 32, 32),  # NULs
            charToRaw("caf"), b(0xe9), charToRaw("    "))  # Latin-1 e-acute
  r <- decode(pages = rows, page_size = 32, row_start = 0L, row_count = 4L,
              row_len = 8, width = 8L, numeric = FALSE)
  x <- r$out[[1]]
  expect_identical(x[1:3], c("abc", "", "a b"))
  expect_identical(Encoding(x[4]), "bytes")
  expect_identical(iconv(x[4], "latin1", "UTF-8"), "caf\u00e9")
})

test_that("the decoder respects keep, max_rows and out_start", {
  vals <- c(1, 2, 3, 4)
  rows <- writeBin(vals, raw(), size = 8, endian = "little")
  r <- decode(pages = rows, page_size = 32, row_start = 0L, row_count = 4L,
              row_len = 8, keep = c(TRUE, FALSE, TRUE, TRUE))
  expect_identical(r$out[[1]], c(1, 3, 4))
  r <- decode(pages = rows, page_size = 32, row_start = 0L, row_count = 4L,
              row_len = 8, max_rows = 2, out = list(numeric(2)))
  expect_identical(r$out[[1]], c(1, 2))
  out <- list(c(9, 9, 0, 0, 0, 0))
  r <- decode(pages = rows, page_size = 32, row_start = 0L, row_count = 4L,
              row_len = 8, out = out, out_start = 2)
  expect_identical(r$out[[1]], c(9, 9, 1, 2, 3, 4))
})

# ---- 5. random damage ----------------------------------------------------

# Read many copies of real files with random bytes overwritten (1 to 100
# bytes, anywhere in the file). Every read must either return a data.table
# or stop with an R error. This runs in a separate R process: if the reader
# crashed R, callr would report an error here instead of the whole test run
# dying.
test_that("randomly damaged files never crash R", {
  skip_if_not_installed("callr")
  skip_if_not(testthat::is_checking() || identical(Sys.getenv("NOT_CRAN"), "true"),
              "needs the installed package")
  files <- c(example_file(),
             normalizePath(sas_fixture(c("test10.sas7bdat", "test13.sas7bdat",
                                         "cars.sas7bdat", "load_log.sas7bdat"))))
  reps <- if (identical(Sys.getenv("NOT_CRAN"), "true")) 150 else 30
  tab <- callr::r(function(files, reps, seed) {
    library(cdcanthro)
    set.seed(seed)
    out <- character(0)
    for (src in files) for (i in seq_len(reps)) {
      b <- readBin(src, "raw", file.size(src))
      n <- sample(c(1, 2, 5, 20, 100), 1)
      where <- sample(length(b), n, replace = TRUE)
      b[where] <- as.raw(sample(0:255, n, replace = TRUE))
      f <- tempfile(fileext = ".sas7bdat")
      writeBin(b, f)
      out <- c(out, tryCatch({
        x <- suppressWarnings(fread_sas(f, fallback = FALSE))
        if (inherits(x, "data.table")) "ok" else "bad result"
      }, error = function(e) "error"))
      unlink(f)
    }
    table(factor(out, c("ok", "error", "bad result")))
  }, args = list(files = files, reps = reps, seed = 20261221))
  expect_equal(sum(tab), length(files) * reps)
  expect_identical(unname(tab[["bad result"]]), 0L)
})

# ---- 6. agreement with haven ---------------------------------------------

test_that("results agree with haven::read_sas()", {
  skip_if_not_installed("haven")
  strip <- function(x) { attributes(x) <- attributes(x)[intersect(
    names(attributes(x)), c("class", "tzone", "label"))]; x }
  for (f in c(example_file(), sas_fixture(c("test1.sas7bdat", "test7.sas7bdat",
              "test10.sas7bdat", "test13.sas7bdat", "airline.sas7bdat",
              "cars.sas7bdat", "datetime.sas7bdat", "zero_rows.sas7bdat")))) {
    x <- fread_sas(f)
    h <- haven::read_sas(f)
    expect_identical(names(x), names(h), label = basename(f))
    for (v in names(h)) {
      a <- strip(x[[v]]); b <- strip(h[[v]])
      if (inherits(b, "hms")) b <- structure(as.numeric(b), units = "secs",
                                             class = c("hms", "difftime"))
      expect_identical(a, b, label = paste(basename(f), v))
    }
  }
})

# ---- 7. threads ----------------------------------------------------------

test_that("results are identical for any number of threads", {
  # A file large enough for the parallel code to run (more than 10,000 rows
  # and several batches): the example file's 500 rows repeated 60 times.
  skip_if_not_installed("haven")
  d <- as.data.frame(fread_sas(example_file(), labels = FALSE))
  big <- d[rep(seq_len(nrow(d)), 60), ]
  big$id <- sprintf("child%05d", seq_len(nrow(big)))    # a character variable
  big$wt[seq(1, nrow(big), by = 7)] <- NA
  f <- tempfile(fileext = ".sas7bdat")
  suppressWarnings(haven::write_sas(big, f))
  ref <- fread_sas(f, nthreads = 1)
  expect_identical(nrow(ref), 30000L)
  expect_identical(as.data.frame(ref), `rownames<-`(big, NULL))
  for (th in c(2L, 3L, 8L))
    for (b in c(0.05, 64))
      expect_identical(fread_sas(f, nthreads = th, batch_mb = b), ref,
                       label = paste(th, "threads, batch", b))
  expect_identical(fread_sas(f, nthreads = 4, n_max = 12345), ref[1:12345])
  expect_identical(fread_sas(f, nthreads = 4, cols = c("id", "wt")),
                   ref[, c("id", "wt")])
})

test_that("pages read with pread() and with readBin() give the same result", {
  for (f in c(example_file(), sas_fixture(c("test10.sas7bdat", "test13.sas7bdat",
                                             "load_log.sas7bdat")))) {
    a <- fread_sas(f, nthreads = 2)
    old <- options(cdcanthro.sas_readbin = TRUE)
    b <- fread_sas(f, nthreads = 2)
    options(old)
    expect_identical(a, b, label = basename(f))
  }
  # A file cut off in the middle of a page: the same error both ways.
  bytes <- readBin(example_file(), "raw", file.size(example_file()))
  g <- tempfile(); writeBin(bytes[1:(8192 + 4096 * 3 + 100)], g)
  expect_error(fread_sas(g), "corrupt file")
  old <- options(cdcanthro.sas_readbin = TRUE)
  expect_error(fread_sas(g), "corrupt file")
  options(old)
})

test_that("the file reader checks its arguments and the file", {
  skip_on_os("windows")                    # not used on Windows
  pread <- function(path, offset, n, nthreads = 2L)
    .Call(cdcanthro:::C_sas7bdat_pread, path, offset, n, nthreads)
  f <- normalizePath(example_file())
  bytes <- readBin(f, "raw", file.size(f))
  expect_identical(pread(f, 0, as.double(length(bytes))), bytes)
  expect_identical(pread(f, 8192, 4096), bytes[8192 + 1:4096])
  expect_identical(pread(f, 100, 0), raw(0))
  expect_error(pread(f, 0, length(bytes) + 1), "ends in the middle of a page")
  expect_error(pread(f, length(bytes) - 10, 100), "ends in the middle of a page")
  expect_error(pread(tempfile(), 0, 10), "cannot open")
  expect_error(pread(f, -1, 10), "invalid offset")
  expect_error(pread(f, 0.5, 10), "invalid offset")
  expect_error(pread(f, 0, -1), "invalid number of bytes")
  expect_error(pread(f, 0, NA_real_), "invalid number of bytes")
  expect_error(pread(NA_character_, 0, 10), "single file name")
  expect_error(pread(f, 0L, 10), "must be a single double")
})

test_that("the decoder gives identical results with threads", {
  vals <- c(seq(-5000, 5000, by = 0.25), NA)                 # 40,002 values
  rows <- writeBin(vals, raw(), size = 8, endian = "little")
  # 401 pages of 800 bytes, 100 rows of 8 bytes each (the last page has 2)
  pages <- c(rows, raw(401 * 800 - length(rows)))
  cnt <- c(rep(100L, 400), 2L)
  keep <- rep(c(TRUE, TRUE, FALSE), length.out = length(vals))
  args <- list(pages = pages, page_size = 800, page_idx = 0:400,
               row_start = rep(0L, 401), row_count = cnt, row_len = 8)
  one <- do.call(decode, c(args, nthreads = 1L))$out[[1]]
  expect_identical(one, vals)
  for (th in c(2L, 4L, 8L)) {
    expect_identical(do.call(decode, c(args, nthreads = th))$out[[1]], vals)
    r <- do.call(decode, c(args, list(keep = keep, nthreads = th)))
    expect_identical(r$out[[1]], vals[keep])
    r <- do.call(decode, c(args, list(keep = keep, max_rows = 20001,
                                      out = list(numeric(20001)), nthreads = th)))
    expect_identical(r$out[[1]], vals[keep][1:20001])
  }
})

# ---- 8. factors ----------------------------------------------------------

# What factor_max should give: character columns with at most `mx` distinct
# values converted to factors, everything else unchanged.
as_factors <- function(x, mx) {
  x <- data.table::copy(x)
  for (k in names(x)) {
    s <- as.vector(x[[k]])
    if (!is.character(s) || !length(s) || data.table::uniqueN(s) > mx) next
    f <- factor(s, levels = sort(unique(s), method = "radix"))
    attr(f, "label") <- attr(x[[k]], "label")
    data.table::set(x, j = k, value = f)
  }
  x
}

test_that("factor_max gives the same factors as converting afterwards", {
  for (f in sas_fixture(c("test1.sas7bdat", "test10.sas7bdat",
                          "test13.sas7bdat", "load_log.sas7bdat",
                          "names.sas7bdat", "zero_rows.sas7bdat"))) {
    x <- fread_sas(f)
    for (mx in c(1, 3, 100)) for (b in c(0.01, 64))
      expect_equal(fread_sas(f, factor_max = mx, batch_mb = b),
                   as_factors(x, mx), tolerance = 0,
                   label = paste(basename(f), mx, b))
  }
  # deleted rows, and some variables above and some below the limit
  y <- fread_sas(sas_fixture("load_log.sas7bdat"), factor_max = 100)
  expect_identical(nrow(y), 2088L)
  expect_true(any(vapply(y, is.factor, NA)) && any(vapply(y, is.character, NA)))
  # off by default
  expect_false(any(vapply(fread_sas(sas_fixture("test1.sas7bdat")), is.factor, NA)))
})

test_that("the limit is exact, also when it is passed on the last row", {
  skip_if_not_installed("haven")
  n <- 20000
  v <- sprintf("v%03d", rep_len(100:1, n))
  d <- data.frame(exact = v, late = c(v[-n], "zzz"),
                  blank = rep_len(c("", "x", " x"), n),
                  latin = rep_len(c("caf\u00e9", "\u00fcber", "a"), n),
                  id = sprintf("id%05d", seq_len(n)), num = as.numeric(seq_len(n)))
  attr(d$exact, "label") <- "Exactly 100 values"
  f <- tempfile(fileext = ".sas7bdat")
  suppressWarnings(haven::write_sas(d, f))
  ref <- fread_sas(f)
  for (th in c(1, 2, 8)) for (b in c(0.05, 64)) {
    x <- fread_sas(f, factor_max = 100, nthreads = th, batch_mb = b)
    expect_identical(vapply(x, function(z) class(z)[1], ""),
                     c(exact = "factor", late = "character", blank = "factor",
                       latin = "factor", id = "character", num = "numeric"))
    expect_identical(x$late, d$late)
    expect_equal(x, as_factors(ref, 100), tolerance = 0)
  }
  expect_identical(levels(x$blank), c("", " x", "x"))
  expect_identical(attr(x$exact, "label"), "Exactly 100 values")
  # n_max: only the rows read count towards the limit
  expect_s3_class(fread_sas(f, factor_max = 100, n_max = 50)$id, "factor")
  expect_type(fread_sas(f, factor_max = 100, n_max = 101)$id, "character")
})

test_that("factor_max also applies to files read with haven", {
  skip_if_not_installed("haven")
  suppressMessages(x <- fread_sas(sas_fixture("test2.sas7bdat"), factor_max = 100))
  y <- fread_sas(sas_fixture("test1.sas7bdat"), factor_max = 100)
  expect_true(any(vapply(x, is.factor, NA)))
  # haven's own metadata: format.sas and width up to 2.5, haven_meta from 2.6
  expect_equal(as.data.frame(x), as.data.frame(y),
               ignore_attr = c("format.sas", "width", "haven_meta"))
})

test_that("the C++ factor code checks its arguments", {
  rows <- charToRaw("aabbaacc")
  dec <- function(...) {
    a <- list(pages = rows, page_size = 8, row_start = 0L, row_count = 4L,
              row_len = 2, width = 2L, numeric = FALSE, out = list(integer(4)),
              lev = list(raw(6)), nlev = integer(1), fmax = 3L)
    new <- list(...); a[names(new)] <- new
    do.call(decode, a)
  }
  expect_identical(dec()$out[[1]], c(1L, 2L, 1L, 3L))
  expect_identical(dec(fmax = 2L)$out[[1]], c("aa", "bb", "aa", "cc"))
  expect_error(dec(lev = list(raw(5))), "invalid level table")
  expect_error(dec(lev = list(NULL)), "invalid level table")
  expect_error(dec(lev = list()), "invalid factor arguments")
  expect_error(dec(nlev = 4L), "invalid level table")
  expect_error(dec(nlev = -1L), "invalid level table")
  expect_error(dec(nlev = 0), "invalid factor arguments")
  expect_error(dec(fmax = NA_integer_), "invalid factor arguments")
  expect_error(dec(fmax = 10001L), "invalid factor arguments")
  expect_error(dec(out = list(integer(3))), "wrong type or length")
  levels_c <- function(...) .Call(cdcanthro:::C_sas7bdat_levels, ...)
  expect_identical(levels_c(charToRaw("a bb"), 2L, 2L), c("a", "bb"))
  expect_error(levels_c(raw(4), 3L, 2L), "invalid level table")
  expect_error(levels_c(raw(4), NA_integer_, 2L), "invalid level table")
  recode <- function(x, m) .Call(cdcanthro:::C_sas7bdat_recode, x, m, 2L)
  expect_error(recode(list(c(1L, 3L) + 0L), list(1:2)), "out of range")
  expect_error(recode(list(c(1L, NA) + 0L), list(1:2)), "out of range")
  expect_error(recode(list(1L), list()), "invalid recode arguments")
})
