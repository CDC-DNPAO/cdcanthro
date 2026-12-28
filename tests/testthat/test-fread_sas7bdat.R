# Tests for fread_sas() and sas_vars().
#
# 1. Files made by SAS (fixtures/sas7bdat, from the pandas test suite; see the
#    README there), compared with pandas' expected values: every combination
#    of 32/64-bit and little/big-endian, truncated numerics, dates, deleted
#    rows, zero rows, and files compressed with COMPRESS=CHAR (RLE) and
#    COMPRESS=BINARY (RDC).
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
# 8. Factors (factor_levels): the same as reading text and converting it.
# 9. Compressed files: decoded exactly like their uncompressed twin, each
#    RLE and RDC command checked on hand-made rows, and every case in which
#    the readers disagree, or the file is unusual, handed to haven.
# 10. Repeated text: reading text as codes, with a table of the distinct
#    values, gives the same strings as making one for every row, also when
#    the table grows or is given up part-way; invalid tables are errors.

sas_fixture <- function(f) test_path("fixtures", "sas7bdat", f)
# All text as character: for tests that compare text with other sources.
fread_chr <- function(...) fread_sas(..., factor_levels = 0)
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
    x <- fread_chr(sas_fixture(paste0(f, ".sas7bdat")), dates = FALSE,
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
  expect_identical(sas_vars(sas_fixture("airline.sas7bdat"))$width,
                   c(4L, 8L, 8L, 8L, 8L, 8L))
  expect_identical(as.vector(a$YEAR), round(e$YEAR))  # 4-byte variable: years
  for (v in c("Y", "W", "R", "L", "K"))
    expect_equal(a[[v]], e[[v]], tolerance = 1e-10, ignore_attr = TRUE)

  cars <- fread_sas(sas_fixture("cars.sas7bdat"))
  expect_identical(sas_vars(sas_fixture("cars.sas7bdat"))$width,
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
  expect_identical(attr(sas_vars(f), "rows"), 2088)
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

test_that("compressed files (COMPRESS=CHAR and BINARY) are decoded", {
  ref <- fread_sas(sas_fixture("test1.sas7bdat"))      # the same data
  expect_identical(attr(sas_vars(sas_fixture("test1.sas7bdat")), "compression"),
                   "none")
  # test2: 32-bit little-endian, RLE; test14: 64-bit big-endian, RDC
  fx <- c(test2 = "RLE", test14 = "RDC")
  for (nm in names(fx)) {
    g <- sas_fixture(paste0(nm, ".sas7bdat"))
    v <- sas_vars(g)
    expect_identical(attr(v, "compression"), fx[[nm]])
    expect_null(attr(v, "unsupported"))
    expect_silent(x <- fread_sas(g, fallback = FALSE))
    expect_identical(x, ref)
    for (nt in 1:2) expect_identical(fread_sas(g, nthreads = nt, batch_mb = 0.001), ref)
    expect_identical(fread_chr(g), fread_chr(sas_fixture("test1.sas7bdat")))
    expect_identical(fread_sas(g, cols = c("Column3", "Column1")),
                     ref[, c("Column3", "Column1")])
    for (n in c(0, 3))
      expect_identical(fread_sas(g, n_max = n),
                       fread_sas(sas_fixture("test1.sas7bdat"), n_max = n))
  }
})

test_that("SAS names that are not syntactic in R get a leading '.'", {
  f <- sas_fixture("names.sas7bdat")
  sas <- c("_TYPE_", "_FREQ_", "if", "NA", "TRUE", "wt", "in", "NA_real_", "If")
  r   <- c("._TYPE_", "._FREQ_", ".if", ".NA", ".TRUE", "wt", ".in",
           ".NA_real_", "If")
  x <- fread_chr(f)
  expect_identical(names(x), r)
  expect_identical(make.names(names(x)), names(x))   # all syntactic now
  expect_identical(sas_vars(f)$name, sas)       # names as stored
  expect_identical(x$.if, c(1.5, 2.5, NA))
  expect_identical(x$.NA, c("a", "b", ""))
  expect_identical(x$If, c(4, 5, 6))                 # "If" is not reserved
  # cols takes SAS names, R names or a mix; the result has the R names
  want <- x[, c(".if", "._TYPE_", "wt")]
  expect_identical(fread_chr(f, cols = c("if", "_TYPE_", "wt")), want)
  expect_identical(fread_chr(f, cols = c(".if", "._TYPE_", "wt")), want)
  expect_identical(fread_chr(f, cols = c("if", "._TYPE_", "wt")), want)
  expect_error(fread_chr(f, cols = c("if", ".if")), "same variable twice")
  expect_error(fread_chr(f, cols = c("._x", "nope")), "not in file: ._x, nope")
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

  v <- sas_vars(example_file())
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
  expect_error(fread_sas(f, factor_levels = -1), "factor_levels")
  expect_error(fread_sas(f, factor_levels = NA), "factor_levels")
  expect_error(fread_sas(f, factor_levels = 10001), "factor_levels")
  expect_error(fread_sas(f, factor_levels = TRUE), "factor_levels")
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

# Rearrange the pages of a 64-bit little-endian file. `order` gives the pages
# (1-based) of the new file; NA inserts an index page (type 0x8000) filled
# with bytes that would be nonsense if read as metadata.
repage <- function(src, order) {
  b <- readBin(src, "raw", file.size(src))
  i4 <- function(o) readBin(b[o + 1:4], "integer", size = 4, endian = "little")
  a1 <- if (b[36] == as.raw(0x33)) 4 else 0
  hdr <- i4(196 + a1); ps <- i4(200 + a1)
  stopifnot(b[33] == as.raw(0x33), b[38] == as.raw(1))
  index <- rep(as.raw(0xff), ps)
  index[33:34] <- as.raw(c(0x00, 0x80))
  head <- b[seq_len(hdr)]
  head[204 + a1 + 1:4] <- le_bytes(length(order), 4)          # page count
  pages <- lapply(order, function(k)
    if (is.na(k)) index else b[hdr + (k - 1) * ps + seq_len(ps)])
  f <- tempfile(fileext = ".sas7bdat")
  writeBin(c(head, unlist(pages)), f)
  f
}
n_pages <- function(f) cdcanthro:::sb_meta(f)$page_count

test_that("index pages are skipped, wherever they are", {
  f <- example_file()
  ref <- fread_sas(f)
  n <- n_pages(f)
  for (o in list(c(1:n, NA), c(1:n, NA, NA), c(1:3, NA, 4:n), c(1, NA, 2:n),
                 c(NA, 1:n))) {
    g <- repage(f, o)
    expect_identical(fread_sas(g), ref)
    expect_identical(fread_sas(g, batch_mb = 0.001), ref)
    if (requireNamespace("haven", quietly = TRUE))
      expect_equal(haven::read_sas(g), ref, ignore_attr = TRUE)
  }
})

test_that("compressed files with index pages are decoded", {
  skip_if_not_installed("haven")
  skip_if_not("compress" %in% names(formals(haven::write_sas)),
              "haven::write_sas() cannot write compressed files")
  d <- data.frame(id = sprintf("id%06d", 1:30000), x = as.numeric(1:30000),
                  blank = rep_len(c("", "abc"), 30000))
  methods <- c(char = "RLE", binary = "RDC")
  for (k in names(methods)) {
    cm <- methods[[k]]
    f <- tempfile(fileext = ".sas7bdat")
    suppressWarnings(haven::write_sas(d, f, compress = k))
    n <- n_pages(f)
    expect_gt(n, 5)
    for (o in list(1:n, c(1:n, NA), c(1:2, NA, 3:n, NA, NA))) {
      g <- repage(f, o)
      expect_identical(attr(sas_vars(g), "compression"), cm)
      expect_silent(x <- fread_chr(g, fallback = FALSE))
      expect_equal(as.data.frame(x), d, ignore_attr = TRUE)
      expect_equal(as.data.frame(fread_chr(g, n_max = 7, batch_mb = 0.001)),
                   d[1:7, ], ignore_attr = TRUE)
      expect_identical(sas_vars(g)$name, names(d))
    }
  }
})

test_that("metadata pages after, or among, the data pages are found", {
  skip_if_not_installed("haven")
  d <- as.data.frame(matrix(as.numeric(1:75000), 50, 1500))
  for (k in seq_along(d)) attr(d[[k]], "label") <- paste("Label", k)
  f <- tempfile(fileext = ".sas7bdat")
  suppressWarnings(haven::write_sas(d, f))
  ref <- fread_sas(f)
  expect_identical(attr(ref$V1500, "label"), "Label 1500")
  n <- n_pages(f)
  b <- readBin(f, "raw", file.size(f))
  m <- cdcanthro:::sb_meta(f)
  type <- vapply(seq_len(n), function(k)
    as.integer(b[m$hdr_len + (k - 1) * m$page_size + 34]), 1L)
  meta <- which(type %in% c(0L, 2L)); data <- which(type == 1L)
  expect_gt(length(meta), 1); expect_gt(length(data), 2)
  first <- head(meta, -1); last <- tail(meta, 1)
  for (o in list(c(first, data, last), c(first, data, last, NA),
                 c(first, head(data, -1), last, tail(data, 1)),
                 c(first, data[1], last, NA, data[-1]))) {
    g <- repage(f, o)
    x <- fread_sas(g)
    expect_equal(haven::read_sas(g), x, ignore_attr = TRUE)
    # The page moved can also hold a few rows, which then come later.
    expect_equal(x[order(x$V1), ], ref)
  }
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
                   nlev = integer(length(offset)), fmax = 0L,
                   seen = vector("list", length(offset))) {
  if (is.null(out)) {
    n <- if (is.null(keep)) sum(row_count) else sum(keep, na.rm = TRUE)
    out <- lapply(numeric, function(x) if (isFALSE(x)) character(n) else numeric(n))
  }
  n <- .Call(cdcanthro:::C_sas7bdat_decode, pages, page_size, page_idx,
             row_start, row_count, keep, row_len, offset, width, numeric,
             big, max_rows, out, out_start, nthreads,
             lev, nlev, fmax, seen)
  list(n = n, out = out, seen = seen)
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

test_that("labels in the file's encoding are converted to UTF-8", {
  # The example file, marked as Windows-1252, with an accented letter in a label
  b <- readBin(example_file(), "raw", 1e6)
  b[71] <- as.raw(62)
  at <- grepRaw("Weight (kg)", b, fixed = TRUE)
  b[at + 1] <- as.raw(0xe9)
  f <- tempfile(fileext = ".sas7bdat")
  writeBin(b, f)
  expect_identical(attr(fread_sas(f)$wt, "label"), "W\u00e9ight (kg)")
  v <- sas_vars(f)
  expect_identical(v$label[v$name == "wt"], "W\u00e9ight (kg)")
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
    data.table::setDTthreads(2)          # CRAN allows at most 2 threads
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
    x <- fread_chr(f)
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
  for (b in c(0.05, 64))                 # CRAN allows at most 2 threads
    expect_identical(fread_sas(f, nthreads = 2, batch_mb = b), ref,
                     label = paste("2 threads, batch", b))
  expect_identical(fread_sas(f, nthreads = 2, n_max = 12345), ref[1:12345])
  expect_identical(fread_sas(f, nthreads = 2, cols = c("id", "wt")),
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
  for (th in 1:2) {
    expect_identical(do.call(decode, c(args, nthreads = th))$out[[1]], vals)
    r <- do.call(decode, c(args, list(keep = keep, nthreads = th)))
    expect_identical(r$out[[1]], vals[keep])
    r <- do.call(decode, c(args, list(keep = keep, max_rows = 20001,
                                      out = list(numeric(20001)), nthreads = th)))
    expect_identical(r$out[[1]], vals[keep][1:20001])
  }
})

# ---- 8. factors ----------------------------------------------------------

# What factor_levels should give: character columns with at most `mx` distinct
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

test_that("factor_levels gives the same factors as converting afterwards", {
  for (f in sas_fixture(c("test1.sas7bdat", "test10.sas7bdat",
                          "test13.sas7bdat", "load_log.sas7bdat",
                          "names.sas7bdat", "zero_rows.sas7bdat"))) {
    x <- fread_chr(f)
    for (mx in c(1, 3, 100)) for (b in c(0.01, 64))
      expect_equal(fread_sas(f, factor_levels = mx, batch_mb = b),
                   as_factors(x, mx), tolerance = 0,
                   label = paste(basename(f), mx, b))
  }
  # deleted rows, and some variables above and some below the limit
  y <- fread_sas(sas_fixture("load_log.sas7bdat"), factor_levels = 100)
  expect_identical(nrow(y), 2088L)
  expect_true(any(vapply(y, is.factor, NA)) && any(vapply(y, is.character, NA)))
# the default is 10, and 0 turns factors off
  f <- sas_fixture("load_log.sas7bdat")
  x <- fread_sas(f)
  expect_identical(x, fread_sas(f, factor_levels = 10))
  expect_equal(x, as_factors(fread_chr(f), 10), tolerance = 0)
  expect_true(any(vapply(x, is.factor, NA)) && any(vapply(x, is.character, NA)))
  expect_false(any(vapply(fread_chr(f), is.factor, NA)))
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
  for (th in c(1, 2)) for (b in c(0.05, 64)) {
    x <- fread_sas(f, factor_levels = 100, nthreads = th, batch_mb = b)
    expect_identical(vapply(x, function(z) class(z)[1], ""),
                     c(exact = "factor", late = "character", blank = "factor",
                       latin = "factor", id = "character", num = "numeric"))
    expect_identical(x$late, d$late)
    expect_equal(x, as_factors(ref, 100), tolerance = 0)
  }
  expect_identical(levels(x$blank), c("", " x", "x"))
  expect_identical(attr(x$exact, "label"), "Exactly 100 values")
  # n_max: only the rows read count towards the limit
  expect_s3_class(fread_sas(f, factor_levels = 100, n_max = 50)$id, "factor")
  expect_type(fread_sas(f, factor_levels = 100, n_max = 101)$id, "character")
})

test_that("factor_levels also applies to files read with haven", {
  skip_if_not_installed("haven")
  f <- sas_fixture("test1.sas7bdat")
  suppressMessages(x <- cdcanthro:::sb_fallback(f, NULL, Inf, "a test", TRUE,
                                                100L))
  y <- fread_sas(f, factor_levels = 100)
  expect_true(any(vapply(x, is.factor, NA)))
  # haven's own metadata: format.sas and width up to 2.5, haven_meta from 2.6
  expect_equal(as.data.frame(x), as.data.frame(y),
               ignore_attr = c("format.sas", "width", "haven_meta"))
})

test_that("dates after the year 4000 are right", {
  # SAS has no 29 February in the years 4000 and 8000; 2936547 is its 31DEC9999
  s <- c(0, 24466, 745153, 745154, 2206122, 2206123, 2936547, NA)
  d <- c("1960-01-01", "2026-12-26", "4000-02-28", "4000-03-01", "8000-02-28",
         "8000-03-01", "9999-12-31", NA)
  x <- cdcanthro:::sb_as_date(s, "DATE9")
  expect_identical(format(x), d)
  expect_identical(cdcanthro:::sb_undate(x), s)
  t <- cdcanthro:::sb_as_date(s * 86400 + 86399.5, "DATETIME20.")
  expect_identical(format(t, "%Y-%m-%d %H:%M:%S"),
                   ifelse(is.na(d), NA, paste(d, "23:59:59")))
  expect_identical(cdcanthro:::sb_undate(t), s * 86400 + 86399.5)
  for (e in list(numeric(0), NA_real_, c(NA_real_, NA_real_)))
    expect_silent(expect_identical(as.numeric(cdcanthro:::sb_as_date(e, "DATE9")), e))

  # Files with these dates, read directly, and with haven (any version)
  skip_if_not_installed("haven")
  f <- tempfile(fileext = ".sas7bdat")
  g <- tempfile(fileext = ".xpt")
  df <- data.frame(d = structure(s - 3653, class = "Date"))    # as SAS stores them
  if (utils::packageVersion("haven") >= "2.6.0") df$d <- as.Date(d)
  suppressWarnings(haven::write_sas(df, f))
  haven::write_xpt(df, g)
  expect_identical(format(fread_sas(f)$d), d)
  expect_identical(format(fread_xpt(g)$d), d)
  expect_equal(fread_sas(f, dates = FALSE)$d, s, ignore_attr = TRUE)
  fb <- function(dates) suppressMessages(
    cdcanthro:::sb_fallback(f, NULL, Inf, "a test", TRUE, 0L, dates))
  expect_identical(format(fb(TRUE)$d), d)
  expect_equal(fb(FALSE)$d, s, ignore_attr = TRUE)
})

test_that("dates and labels also apply to files read with haven", {
  skip_if_not_installed("haven")
  plain <- sas_fixture("test1.sas7bdat")
  extra <- c("format.sas", "width", "haven_meta")  # haven's own attributes
  n_dates <- function(x)
    sum(vapply(x, inherits, NA, c("Date", "POSIXct", "difftime")))
  expect_gt(n_dates(fread_sas(plain)), 0)
  for (dt in c(TRUE, FALSE)) for (lb in c(TRUE, FALSE)) {
    suppressMessages(x <- cdcanthro:::sb_fallback(plain, NULL, Inf, "a test",
                                                  TRUE, 10L, dt, lb))
    y <- fread_sas(plain, dates = dt, labels = lb)
    expect_equal(as.data.frame(x), as.data.frame(y), ignore_attr = extra)
    expect_identical(n_dates(x) > 0, dt)
  }
  # each kind of date, with and without its label
  f <- sas_fixture("datetime.sas7bdat")
  fb <- function(...) suppressMessages(
    cdcanthro:::sb_fallback(f, NULL, Inf, "a test", TRUE, 0L, ...))
  expect_equal(as.data.frame(fb(dates = FALSE)),
               as.data.frame(fread_sas(f, dates = FALSE)), ignore_attr = extra)
  t <- structure(c(3600, NA), units = "secs", class = c("hms", "difftime"),
                 label = "Time")
  expect_identical(cdcanthro:::sb_undate(t),
                   structure(c(3600, NA), label = "Time"))
  # labels, on a file that has them
  f <- sas_fixture("cars.sas7bdat")
  has <- function(x) any(vapply(x, function(z) !is.null(attr(z, "label")), NA))
  expect_true(has(fb()))
  expect_false(has(fb(labels = FALSE)))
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
  # one value too many: codes for the table of distinct strings instead
  r <- dec(fmax = 2L)
  expect_identical(r$seen[[1]][[2]][r$out[[1]]], c("aa", "bb", "aa", "cc"))
  expect_error(dec(lev = list(raw(5))), "invalid level table")
  expect_error(dec(lev = list(NULL)), "invalid level table")
  expect_error(dec(lev = list()), "invalid factor arguments")
  expect_error(dec(nlev = 4L), "invalid level table")
  expect_error(dec(nlev = -2L), "invalid level table")
  expect_error(dec(nlev = -1L, out = list(integer(5)), out_start = 1),
               "invalid text table")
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

# ---- 9. Compressed files ------------------------------------------------------

# A one-page, 32-bit little-endian file body (no header) holding one
# subheader: `data` at byte 512, with pointer codes `comp` and `type`.
# Passed straight to the C routine that finds and decompresses rows.
inflate_page <- function(data, comp = 4L, type = 1L, n_sub = 1L, off = 512L,
                         len = length(data), page_type = 0L, ps = 1024L) {
  p <- raw(ps)
  le <- function(x, size) writeBin(as.integer(x), raw(), size = size,
                                   endian = "little")
  p[17:18] <- le(page_type, 2)
  p[21:22] <- le(n_sub, 2)
  p[25:28] <- le(off, 4)
  p[29:32] <- le(len, 4)
  p[33] <- as.raw(comp)
  p[34] <- as.raw(type)
  i <- off + seq_along(data)
  p[i[i <= ps]] <- data[i <= ps]
  p
}
inflate <- function(data, row_len, method = "RLE", started = FALSE,
                    max_rows = 10, ps = 1024L, ...) {
  .Call(cdcanthro:::C_sas7bdat_inflate, inflate_page(data, ps = ps, ...), as.double(ps),
        c(0L, 0L), as.double(row_len), match(method, c("RLE", "RDC")),
        as.double(max_rows), started, 1L, 1L)
}
# The decompressed row, or the status code if there is none.
unpack <- function(...) {
  z <- inflate(...)
  if (z$status != 0L) return(z$status)
  z$block[seq_len(length(z$block) / max(z$n, 1))]
}
rb <- function(...) as.raw(c(...))
txt <- function(x) charToRaw(x)

test_that("each RLE command decodes as ReadStat, pandas and Parso agree", {
  expect_identical(unpack(rb(0x80, 0x41), 1), txt("A"))           # copy 1
  expect_identical(unpack(c(rb(0x82), txt("xyz")), 3), txt("xyz"))  # copy 3
  for (hi in 8:11) {                                              # copy 1-64
    n <- 1 + 16 * (hi - 8) + 5
    expect_identical(unpack(c(rb(hi * 16 + 5), as.raw(1:n)), n), as.raw(1:n))
  }
  long <- as.raw(rep_len(1:200, 64 + 3 + 256))                   # copy 64+
  expect_identical(unpack(c(rb(0x01, 3), long), length(long)), long)
  big <- as.raw(rep_len(1:250, 4096 + 64 + 2))                    # copy 4160+
  expect_identical(unpack(c(rb(0x10, 2), big), length(big), ps = 8192L), big)
  expect_identical(unpack(rb(0x40, 2, 0x58), 20), as.raw(rep(0x58, 20)))
  expect_identical(unpack(rb(0x51, 1), 274), as.raw(rep(0x40, 274)))  # @
  expect_identical(unpack(rb(0x60, 0), 17), as.raw(rep(0x20, 17)))    # blank
  expect_identical(unpack(rb(0x70, 3), 20), raw(20))                  # NUL
  expect_identical(unpack(rb(0xC2, 0x07), 5), as.raw(rep(7, 5)))      # byte
  expect_identical(unpack(rb(0xD1), 3), as.raw(rep(0x40, 3)))
  expect_identical(unpack(rb(0xE0), 2), txt("  "))
  expect_identical(unpack(rb(0xF4), 6), raw(6))
  # a row of several commands
  expect_identical(unpack(c(rb(0x81), txt("ab"), rb(0xE1, 0xC0, 0x2A)), 8),
                   txt("ab   ***"))
})

test_that("RLE commands the readers disagree on, and bad rows, go to haven", {
  expect_identical(unpack(rb(0x20, 1), 97), 9L)       # ReadStat: copy 96+
  expect_identical(unpack(rb(0x30, 1), 10), 9L)       # unknown to all
  expect_identical(unpack(rb(0x41, 2, 0x58), 20), 9L) # length rule differs
  expect_identical(unpack(c(rb(0x82), txt("xy")), 3), 8L)    # input runs out
  expect_identical(unpack(c(rb(0x82), txt("xyz")), 4), 8L)   # too short
  expect_identical(unpack(c(rb(0x82), txt("xyz")), 2), 8L)   # too long
  expect_identical(unpack(c(rb(0x83), txt("xyz")), 4), 8L)   # input runs out
  expect_identical(unpack(rb(0xC2), 5), 8L)                  # no byte to repeat
  expect_identical(unpack(rb(0x40, 2), 20), 8L)
  expect_identical(unpack(rb(0x00), 64), 8L)
  expect_identical(unpack(c(rb(0xE0), rb(0)), 2), 8L)        # bytes left over
})

test_that("each RDC command decodes as ReadStat, pandas and Parso agree", {
  lit <- txt("abcdefghijklmnop")
  expect_identical(unpack(c(rb(0, 0), lit), 16, "RDC"), lit)        # literals
  expect_identical(unpack(rb(0x80, 0, 0x02, 0x5A), 5, "RDC"),       # run 3-18
                   txt("ZZZZZ"))
  expect_identical(unpack(rb(0x80, 0, 0x11, 0x02, 0x5A), 52, "RDC"),  # 19+
                   as.raw(rep(0x5A, 1 + 2 * 16 + 19)))
  # "abc" then a 3-byte copy from 3 back: "abcabc"
  expect_identical(unpack(c(rb(0x10, 0), txt("abc"), rb(0x30, 0)), 6, "RDC"),
                   txt("abcabc"))
  # 20 literals, then a 16-byte copy (long form) from 19 back
  l20 <- as.raw(65:84)
  expect_identical(
    unpack(c(rb(0, 0), l20[1:16], rb(0x08, 0), l20[17:20], rb(0x20, 1, 0)), 36,
           "RDC"),
    c(l20, l20[2:17]))
})

test_that("RDC copies the readers disagree on, and bad rows, go to haven", {
  # a 4-byte copy from 3 back overlaps its own output
  expect_identical(unpack(c(rb(0x10, 0), txt("abc"), rb(0x40, 0)), 7, "RDC"), 9L)
  # a copy from before the start of the row
  expect_identical(unpack(c(rb(0x10, 0), txt("abc"), rb(0x31, 0)), 6, "RDC"), 8L)
  expect_identical(unpack(rb(0, 0), 1, "RDC"), 8L)          # control word only
  expect_identical(unpack(rb(0), 1, "RDC"), 8L)             # half a word
  expect_identical(unpack(c(rb(0, 0), txt("ab")), 3, "RDC"), 8L)
  expect_identical(unpack(c(rb(0, 0), txt("ab")), 1, "RDC"), 8L)
  expect_identical(unpack(rb(0x80, 0, 0x02), 5, "RDC"), 8L) # run without byte
})

test_that("rows stored uncompressed, metadata, and unusual pointers", {
  row <- txt("xyzw1234")
  expect_identical(unpack(row, 8, comp = 0L), row)          # uncompressed row
  expect_identical(inflate(row, 9, comp = 0L)$status, 7L)   # wrong length
  expect_identical(inflate(row, 8, comp = 0L, type = 0L)$status, 6L)
  # a metadata subheader (row size signature) is skipped, before any row...
  meta <- c(rb(0xF7, 0xF7, 0xF7, 0xF7), raw(20))
  z <- inflate(meta, 8, comp = 0L)
  expect_identical(c(z$status, z$n_found), c(0, 0))
  # ... but not once rows have begun on a page that has rows
  expect_identical(inflate(meta, 8, comp = 0L, started = TRUE)$status, 0L)
  for (cd in c(2L, 3L, 5L, 6L, 9L, 13L))                    # moved, deleted
    expect_identical(inflate(row, 8, comp = cd)$status, 4L)
  expect_identical(inflate(rb(0x81, 1, 2), 2, type = 0L)$status, 6L)
  expect_identical(inflate(row, 8, page_type = 0x0080)$status, 1L)
  expect_identical(inflate(row, 8, page_type = 0x0200)$status, 2L)
  expect_identical(inflate(row, 8, page_type = 0x0300)$status, 3L)
  expect_identical(inflate(row, 8, page_type = 0x9000)$n_found, 0)  # skipped
  expect_identical(inflate(row, 8, comp = 1L)$n_found, 0)           # truncated
  expect_error(inflate(row, 8, off = 1020L), "corrupt file")
  expect_error(inflate(raw(0), 8, off = 10L, len = 8L), "corrupt file")
  expect_error(inflate(row, 8, n_sub = 90L), "corrupt file")
  # max_rows: rows beyond it are counted but not decompressed
  z <- inflate(rb(0x80, 0x41), 1, max_rows = 0)
  expect_identical(c(z$n, z$n_found), c(0, 1))
})

test_that("the C routine checks its arguments", {
  p <- inflate_page(rb(0x80, 0x41))
  call <- function(pages = p, ps = 1024, fmt = c(0L, 0L), rl = 1, m = 1L,
                   mx = 1, st = FALSE, rpv = 1L)
    .Call(cdcanthro:::C_sas7bdat_inflate, pages, ps, fmt, rl, m, mx, st, rpv, 1L)
  expect_identical(call()$status, 0L)
  expect_error(call(pages = 1:3), "raw")
  expect_error(call(pages = p[1:1000]), "whole pages")
  expect_error(call(ps = 100), "page size")
  expect_error(call(rl = 0), "row length")
  expect_error(call(rl = 2^25), "row length")
  expect_error(call(fmt = c(2L, 0L)), "fmt")
  expect_error(call(m = 3L), "method")
  expect_error(call(mx = NA_real_), "max_rows")
  expect_error(call(st = NA), "started")
  expect_error(call(rpv = 0L), "rows_per_vpage")
})

# Byte positions in test2.sas7bdat (32-bit little-endian, RLE), read from the
# file rather than hard-coded: the subheader pointers on the first page.
comp_layout <- function(f) {
  h <- readBin(f, "raw", 1024)
  i32 <- function(b, o) readBin(b[o + 1:4], "integer", size = 4, endian = "little")
  hl <- i32(h, 196); ps <- i32(h, 200)
  p <- readBin(f, "raw", hl + ps)[hl + seq_len(ps)]
  n <- readBin(p[21:22], "integer", size = 2, signed = FALSE, endian = "little")
  ptr <- 24 + 12 * (seq_len(n) - 1)
  d <- data.frame(ptr = hl + ptr, off = hl + vapply(ptr, function(o) i32(p, o), 1L),
                  len = vapply(ptr, function(o) i32(p, o + 4), 1L),
                  comp = as.integer(p[ptr + 9]))
  d$sig <- vapply(seq_len(n), function(k)
    if (d$len[k] >= 4) i32(readBin(f, "raw", d$off[k] + 4), d$off[k]) else NA, 1L)
  attr(d, "page") <- hl
  d
}

test_that("compressed files that are unusual or damaged go to haven", {
  f <- sas_fixture("test2.sas7bdat")
  d <- comp_layout(f)
  rows <- d[d$comp == 4L, ]
  expect_identical(nrow(rows), 10L)
  goes_to_haven <- function(g, why) {
    expect_error(fread_sas(g, fallback = FALSE), why)
    expect_error(fread_sas(g, fallback = FALSE), "read it with haven")
  }
  # a row marked deleted, or moved (pointer codes 5 and 2)
  for (cd in c(5L, 2L))
    goes_to_haven(patch_file(f, rows$ptr[3] + 8, as.raw(cd), as.raw(4)),
                  "moved, deleted")
  # one compressed byte too few: the row no longer decompresses exactly
  len3 <- writeBin(rows$len[3] - 1L, raw(), size = 4, endian = "little")
  goes_to_haven(patch_file(f, rows$ptr[3] + 4, len3), "did not decompress")
  # the header promises one row more than the file holds
  rs <- d[which(d$sig == -134744073L), ]
  n_at <- rs$off + 6 * 4
  goes_to_haven(patch_file(f, n_at, writeBin(11L, raw(), size = 4,
                                             endian = "little"),
                           writeBin(10L, raw(), size = 4, endian = "little")),
                "10 rows were found but the header says 11")
  # ... but reading fewer rows than that does not need the count
  g <- patch_file(f, n_at, writeBin(11L, raw(), size = 4, endian = "little"))
  expect_identical(fread_sas(g, n_max = 5),
                   fread_sas(sas_fixture("test1.sas7bdat"), n_max = 5))
  # the first page flagged as holding deleted rows
  pt <- attr(d, "page") + 16
  goes_to_haven(patch_file(f, pt, as.raw(0x80), as.raw(0)), "deleted rows")
  # an unknown compression method
  b <- readBin(f, "raw", file.size(f))
  at <- grepRaw("SASYZCRL", b) - 1
  g <- patch_file(f, at, charToRaw("SASYZCRX"))
  expect_match(attr(sas_vars(g), "unsupported"), "does not recognize")
  goes_to_haven(g, "does not recognize")
  # with haven installed, the file is read by haven, with a message
  skip_if_not_installed("haven")
  g <- patch_file(f, rows$ptr[3] + 4, len3)
  expect_message(try(fread_sas(g), silent = TRUE), "reading it with haven")
})

test_that("compressed files agree with haven, when haven is installed", {
  skip_if_not_installed("haven")
  for (f in c("test2.sas7bdat", "test14.sas7bdat")) {
    x <- fread_chr(sas_fixture(f), fallback = FALSE)
    h <- haven::read_sas(sas_fixture(f))
    expect_equal(as.data.frame(x), as.data.frame(h), ignore_attr = TRUE)
  }
})

# ---- 10. repeated text ----------------------------------------------------

# Text that is not a factor is read as codes and made into strings at the end.
# decode() with a character vector in `out` makes a string for every row
# instead, without the table of distinct values: the two must always agree.

# One page of fixed-width text; `x` is a list of raw vectors or strings.
text_page <- function(x, w) {
  as.raw(unlist(lapply(x, function(z) {
    b <- if (is.raw(z)) z else charToRaw(z)
    as.integer(c(b, rep(as.raw(32), w - length(b))))
  })))
}

# Decode the rows in batches of `by`, as codes, and make the strings.
by_codes <- function(b, w, by, keep = NULL, fmax = 0L, max_rows = Inf) {
  n <- length(b) / w
  total <- min(if (is.null(keep)) n else sum(keep), max_rows)
  out <- list(integer(total))
  seen <- vector("list", 1)
  nlev <- 0L + integer(1)
  lev <- list(if (fmax > 0L) raw(fmax * w))
  at <- 0
  for (i in seq(1, n, by = by)) {
    j <- i:min(n, i + by - 1)
    p <- b[((i - 1) * w + 1):(max(j) * w)]
    r <- decode(p, as.numeric(length(p)), 0L, 0L, length(j), if (!is.null(keep)) keep[j],
                as.numeric(w), 0L, w, FALSE, max_rows = total - at, out = out,
                out_start = at, lev = lev, nlev = nlev, fmax = fmax, seen = seen)
    at <- at + r$n
  }
  expect_identical(at, as.numeric(total))
  coded <- is.integer(out[[1]])
  if (coded && nlev != -1L && fmax > 0L)
    return(list(x = .Call(cdcanthro:::C_sas7bdat_levels, lev[[1]], nlev, w)[out[[1]]],
                coded = NA))
  if (coded) .Call(cdcanthro:::C_sas7bdat_text, out, 1L,
                   seen[[1]][[2]][seq_len(seen[[1]][[3]])])
  list(x = out[[1]], coded = coded)
}

by_rows <- function(b, w, keep = NULL, max_rows = Inf)
  decode(b, as.numeric(length(b)), 0L, 0L, as.integer(length(b) / w), keep,
         as.numeric(w), 0L, w, FALSE,
         max_rows = max_rows,
         out = list(character(min(if (is.null(keep)) length(b) / w else sum(keep),
                                  max_rows))))$out[[1]]

test_that("text read as codes is the same as text read row by row", {
  # NUL bytes inside and at the end, blanks, bytes above 127, empty fields:
  # several byte patterns stand for the same string.
  odd <- list("a", as.raw(c(97, 0, 0)), as.raw(c(97, 0, 98)), "a b", " a", "",
              as.raw(c(0, 0, 0)), as.raw(c(0, 97)), as.raw(c(99, 233)),
              as.raw(c(99, 0, 233)), as.raw(c(99, 32, 233)), "abc", "ab", "abd")
  set.seed(1)
  b <- text_page(sample(odd, 3000, TRUE), 3)
  ref <- by_rows(b, 3L)
  expect_true(all(c("a", "a b", " a", "", "abc") %in% ref))
  keep <- sample(c(TRUE, FALSE), 3000, TRUE)
  for (by in c(1, 7, 255, 256, 257, 3000)) for (fmax in c(0L, 1L, 5L, 9L, 100L)) {
    expect_identical(by_codes(b, 3L, by, fmax = fmax)$x, ref)
    expect_identical(by_codes(b, 3L, by, keep, fmax)$x, ref[keep])
    expect_identical(by_codes(b, 3L, by, keep, fmax, 700)$x, ref[keep][1:700])
  }
  expect_true(by_codes(b, 3L, 256)$coded)
})

test_that("the table of distinct values grows, and stops when not useful", {
  set.seed(2)
  n <- 50000
  id <- function(i) sprintf("%-12s", paste0("ID", i))
  cases <- list(
    repeated = list(sample(9000, n, TRUE), TRUE),      # grows from 512 slots
    sorted   = list(sort(sample(9000, n, TRUE)), TRUE),
    unique   = list(sample(n), FALSE),                 # switched off part-way
    twice    = list(c(sample(n / 2), sample(n / 2)), FALSE),
    late     = list(c(rep(1:100, 150), 101:(n - 14900)), TRUE))
  for (k in names(cases)) {
    x <- id(cases[[k]][[1]])
    b <- charToRaw(paste(x, collapse = ""))
    want <- sub(" +$", "", x)
    for (by in c(3000, n)) for (fmax in c(0L, 50L)) {
      r <- by_codes(b, 12L, by, fmax = fmax)
      expect_identical(r$x, want, label = paste(k, by, fmax))
      expect_identical(r$coded, cases[[k]][[2]], label = paste(k, by, fmax, "coded"))
    }
  }
})

test_that("invalid tables of text are errors", {
  b <- charToRaw("aabbccaa")
  go <- function(seen, out = list(integer(4)))
    decode(b, 8, 0L, 0L, 4L, NULL, 2, 0L, 2L, FALSE, out = out, seen = seen)
  good <- function() {
    s <- vector("list", 1)
    go(s)
    s[[1]]
  }
  t0 <- good()
  expect_length(t0, 3)
  expect_identical(t0[[2]][1:3], c("aa", "bb", "cc"))
  expect_identical(t0[[3]], 3)
  bad <- function(i, value) {
    x <- good()
    x[[i]] <- value
    list(x)
  }
  msg <- "invalid text table"
  expect_error(go(list(1:3)), msg)
  expect_error(go(list(FALSE)), msg)
  expect_error(go(list(t0[1:2])), msg)
  expect_error(go(bad(1, raw(100))), msg)                 # not a power of 2
  expect_error(go(bad(1, raw(0))), msg)
  expect_error(go(bad(1, integer(4096))), msg)
  expect_error(go(bad(2, character(3))), msg)
  expect_error(go(bad(2, 1:256)), msg)
  for (v in list(-1, 0.5, 257, NA_real_, NaN, Inf, 3L, c(1, 2)))
    expect_error(go(bad(3, v)), msg)
  expect_error(go(bad(3, 0)), msg)                        # codes above the count
  expect_error(go(bad(1, rep(as.raw(1), 4096))), msg)     # no empty slot
  expect_error(go(list()), "one element per variable")
  expect_error(go(NULL), "one element per variable")
  # codes that point outside the strings
  text <- function(code, s = c("a", "b"), j = 1L, out = list(code))
    .Call(cdcanthro:::C_sas7bdat_text, out, j, s)
  out <- list(c(2L, 1L, 2L))
  text(out = out)
  expect_identical(out[[1]], c("b", "a", "b"))
  for (z in list(0L, 3L, -1L, NA_integer_, .Machine$integer.max))
    expect_error(text(c(1L, z)), "out of range")
  expect_error(text(c(1L, 2L), character(0)), "out of range")
  for (j in list(0L, 2L, NA_integer_)) expect_error(text(1L, j = j), "invalid text")
  expect_error(text(c(1, 2)), "invalid text")
  expect_error(text(1L, s = 1:2), "invalid text")
  expect_error(text(1L, out = 1L), "invalid text")
})

test_that("files with repeated and unique IDs are read correctly", {
  skip_if_not_installed("haven")
  set.seed(3)
  n <- 40000
  d <- data.frame(
    visit  = sprintf("Clinic-%05d-\u00e9", sample(5000, n, TRUE)),
    sorted = sprintf("Clinic-%05d", sort(sample(5000, n, TRUE))),
    unique = sprintf("Child-%06d-\u00fc", sample(n)),
    few    = sample(c("", "x", "y"), n, TRUE),
    num    = as.numeric(seq_len(n)))
  attr(d$visit, "label") <- "ID"
  f <- tempfile(fileext = ".sas7bdat")
  on.exit(unlink(f))
  suppressWarnings(haven::write_sas(d, f))
  for (b in c(0.2, 64)) for (th in c(1, 2)) for (mx in c(0, 10, 10000)) {
    x <- fread_sas(f, batch_mb = b, nthreads = th, factor_levels = mx)
    for (k in names(d))
      expect_identical(if (is.numeric(d[[k]])) as.vector(x[[k]]) else as.character(x[[k]]),
                       as.vector(d[[k]]))
    expect_identical(attr(x$visit, "label"), "ID")
    expect_identical(unique(Encoding(x$unique)), "UTF-8")
  }
  x <- fread_sas(f, n_max = 25001, cols = c("unique", "visit"), factor_levels = 0)
  expect_identical(as.vector(x$unique), d$unique[1:25001])
  expect_identical(as.vector(x$visit), as.vector(d$visit)[1:25001])
})
