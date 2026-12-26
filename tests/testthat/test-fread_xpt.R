# Tests for fread_xpt(), and for sas_vars() on transport files.
#
# 1. Real transport files (fixtures/xpt; see the README there), compared with
#    pandas' expected values, and the example file in inst/extdata.
# 2. Numbers: IBM format, all widths, missing values.
# 3. Files made here byte by byte (make_xpt()): version 5 and 8 headers, long
#    names and labels, padding, blank rows, several datasets in one file.
# 4. Arguments; damaged files must give an R error, not a crash or a wrong
#    result. Random damage is tested in a separate R process.
# 5. The C++ routine that looks for another dataset, called directly.
# 6. Zip files: a real one, and ones made here byte by byte (make_zip()).
# 7. Agreement with haven::read_xpt(), when haven is installed.
# The decoding of factors, repeated text and so on is shared with fread_sas()
# and tested in test-fread_sas7bdat.R.

xpt_fixture <- function(f) test_path("fixtures", "xpt", f)
xpt_example <- function() system.file("extdata", "nhanes_sample.xpt",
                                      package = "cdcanthro")
xpt_chr <- function(...) fread_xpt(..., factor_levels = 0)

# ---- making transport files ---------------------------------------------

# x as a w-byte IBM number; NA as "."
ibm_bytes <- function(x, w = 8) {
  if (is.na(x)) return(c(charToRaw("."), raw(w - 1)))
  if (x == 0) return(raw(w))
  e <- 0
  m <- abs(x)
  while (m >= 1) { m <- m / 16; e <- e + 1 }        # exact: a power of 2
  while (m < 1 / 16) { m <- m * 16; e <- e - 1 }
  b <- integer(7)
  for (i in 1:7) { m <- m * 256; b[i] <- floor(m); m <- m - b[i] }
  as.raw(c(e + 64 + 128 * (x < 0), b))[seq_len(w)]
}
be <- function(x, size) as.raw((x %/% 256^((size - 1):0)) %% 256)
fixed <- function(x, w) {                           # text padded with blanks
  b <- if (is.raw(x)) x else charToRaw(enc2utf8(x))
  c(b, rep(as.raw(0x20), w - length(b)))
}
pad80 <- function(b) c(b, rep(as.raw(0x20), (80 - length(b) %% 80) %% 80))
hdr <- function(name, rest = strrep("0", 30))
  fixed(sprintf("HEADER RECORD*******%-8sHEADER RECORD!!!!!!!%s", name, rest), 80)

# One dataset. `d`: data.frame; widths: bytes per variable (default 8, or the
# widest text). Text columns may be lists of raw vectors.
make_member <- function(d, v8 = FALSE, widths = NULL, formats = "", labels = "",
                        name = "DATA", nsize = 140, long = NULL, npos = NULL,
                        count = v8, rows = NULL) {
  num <- vapply(d, is.numeric, NA)
  if (is.null(widths))
    widths <- ifelse(num, 8, vapply(d, function(x) max(1, nchar(x, "bytes")), 1))
  k <- length(d)
  formats <- rep_len(formats, k)
  labels <- rep_len(labels, k)
  if (is.null(npos)) npos <- cumsum(c(0, widths))[seq_len(k)]
  ns <- lapply(seq_len(k), function(j) {
    b <- c(be(2 - num[[j]], 2), be(0, 2), be(widths[[j]], 2), be(j, 2),
           fixed(substr(names(d)[j], 1, 8), 8), fixed(substr(labels[j], 1, 40), 40),
           fixed(formats[j], 8), be(0, 2), be(0, 2), be(0, 2), raw(2), fixed("", 8),
           be(0, 2), be(0, 2), be(npos[[j]], 4))
    b <- c(b, if (v8) fixed(names(d)[j], 32), raw(nsize - length(b) - 32 * v8))
    stopifnot(length(b) == nsize)
    b
  })
  body <- if (is.null(rows)) unlist(lapply(seq_len(nrow(d)), function(i)
    lapply(seq_len(k), function(j)
      if (num[[j]]) ibm_bytes(d[[j]][i], widths[[j]]) else fixed(d[[j]][[i]], widths[[j]]))))
    else rows
  c(hdr(if (v8) "MEMBV8" else "MEMBER", sprintf("%017d160%07d%d", 0, 0, nsize)),
    hdr(if (v8) "DSCPTV8" else "DSCRPTR"),
    fixed(sprintf("SAS     %-8s%sSASDATA ", name, if (v8) strrep(" ", 24) else ""), 80),
    fixed("25DEC26:12:00:00", 80),
    hdr(if (v8) "NAMSTV8" else "NAMESTR", sprintf("%06d%04d%020d", 0, k, 0)),
    pad80(unlist(ns)), long,
    if (v8) hdr("OBSV8", if (count) sprintf("%15d", nrow(d)) else "") else hdr("OBS"),
    pad80(as.raw(body)))
}
make_xpt <- function(..., v8 = FALSE, members = list(make_member(..., v8 = v8))) {
  f <- tempfile(fileext = ".xpt")
  writeBin(c(hdr(if (v8) "LIBV8" else "LIBRARY"),
             fixed("SAS     SAS     SASLIB  9.4", 80), fixed("25DEC26:12:00:00", 80),
             unlist(members)), f)
  f
}

# ---- 1. real files --------------------------------------------------------

test_that("NHANES transport files give pandas' expected values", {
  for (f in c("SSHSV1_A", "paxraw_d_short")) {
    e <- utils::read.csv(xpt_fixture(paste0(f, ".csv")))
    e[] <- lapply(e, as.numeric)
    x <- fread_xpt(xpt_fixture(paste0(f, ".xpt")), labels = FALSE)
    expect_s3_class(x, "data.table")
    expect_identical(as.list(x), as.list(e), label = f)
  }
  x <- fread_xpt(xpt_fixture("SSHSV1_A.xpt"))
  expect_identical(attr(x$SEQN, "label"), "Respondent sequence number")
})

test_that("date and datetime formats are converted, or not", {
  f <- xpt_fixture("dates.xpt")
  v <- sas_vars(f)
  x <- fread_xpt(f)
  y <- fread_xpt(f, dates = FALSE)
  expect_false(any(vapply(y, inherits, NA, c("Date", "POSIXct"))))
  d <- vapply(x, inherits, NA, "Date")
  s <- vapply(x, inherits, NA, "POSIXct")
  expect_true(any(d) && any(s))
  for (k in names(x)[d])
    expect_equal(as.numeric(x[[k]]), as.vector(y[[k]]) - 3653, label = k)
  for (k in names(x)[s])
    expect_equal(as.numeric(x[[k]]), as.vector(y[[k]]) - 315619200, label = k)
  expect_identical(v$name, names(x))
})

test_that("the example file has the same data as the sas7bdat one", {
  x <- fread_xpt(xpt_example())
  y <- fread_sas(system.file("extdata", "nhanes_sample.sas7bdat", package = "cdcanthro"))
  expect_identical(as.list(x), as.list(y))
  expect_identical(fread_xpt(xpt_example(), cols = c("wt", "sex"), n_max = 7),
                   x[1:7, c("wt", "sex")])
  v <- sas_vars(xpt_example())
  expect_identical(attr(v, "rows"), 500)
  expect_identical(attr(v, "compression"), "none")
  expect_identical(v$name, names(x))
  expect_identical(names(v), c("name", "type", "width", "format", "label"))
})

# ---- 2. numbers -----------------------------------------------------------

# Decode one numeric variable, its values being the rows of matrix b (raw)
ibm <- function(b) {
  w <- ncol(b)
  out <- list(numeric(nrow(b)))
  .Call(cdcanthro:::C_sas7bdat_decode, as.vector(t(b)), as.double(length(b)), 0L,
        0L, nrow(b), NULL, as.double(w), 0L, as.integer(w), TRUE, 2L, Inf, out, 0,
        1L, list(NULL), 0L, 0L, list(NULL))
  out[[1]]
}
bytes <- function(...) do.call(rbind, lapply(c(...), function(x)
  as.raw(strtoi(substring(gsub(" ", "", x), seq(1, 15, 2), seq(2, 16, 2)), 16L))))

test_that("IBM numbers with known values are read exactly", {
  expect_identical(
    ibm(bytes("41 10 00 00 00 00 00 00", "C2 76 A0 00 00 00 00 00",
              "00 00 00 00 00 00 00 00", "40 80 00 00 00 00 00 00",
              "42 64 00 00 00 00 00 00", "C1 10 00 00 00 00 00 00")),
    c(1, -118.625, 0, 0.5, 100, -1))
  # 56 bits of fraction: those beyond a double's 53 are dropped, not rounded
  expect_identical(ibm(bytes("41 FF FF FF FF FF FF FF")), 16 - 2^-49)
  expect_identical(ibm(bytes("41 80 00 00 00 00 00 0F")), 8 + 2^-49)
  expect_identical(ibm(bytes("41 10 00 00 00 00 00 01")), 1 + 2^-52)
  # not normalized: zeros at the front of the fraction
  expect_identical(ibm(bytes("42 01 00 00 00 00 00 00", "4E 00 00 00 00 00 00 01")),
                   c(1, 1))
  # smallest and largest
  expect_identical(ibm(bytes("00 10 00 00 00 00 00 00")), 16^-65)
  expect_identical(ibm(bytes("7F 10 00 00 00 00 00 00")), 16^62)
  expect_identical(ibm(bytes("7F FF FF FF FF FF FF FF", "FF FF FF FF FF FF FF FF")),
                   c(Inf, -Inf))
})

test_that("missing values are NA in every width", {
  for (w in 2:8) {
    b <- t(vapply(c(".", "_", LETTERS), function(x) c(charToRaw(x), raw(w - 1)), raw(w)))
    x <- ibm(b)
    expect_true(all(is.na(x) & !is.nan(x)), label = paste("width", w))
    expect_identical(ibm(matrix(raw(2 * w), 2)), c(0, 0))
  }
})

test_that("random doubles survive a round trip, and short widths lose the end", {
  set.seed(1)
  x <- c(rnorm(2000), rnorm(500) * 10^runif(500, -70, 70), 1:500, -(1:50) / 8, NA, 0)
  expect_identical(ibm(do.call(rbind, lapply(x, ibm_bytes))), x)
  for (w in 3:7) {
    k <- c(0, 1, -1, 255, 8192, NA)
    expect_identical(ibm(do.call(rbind, lapply(k, ibm_bytes, w))), k)
    y <- ibm(do.call(rbind, lapply(x, ibm_bytes, w)))
    ok <- !is.na(x) & x != 0
    expect_true(all(abs(y[ok]) <= abs(x[ok])))
    expect_lt(max(abs(y[ok] / x[ok] - 1)), 16^(3 - 2 * w))
  }
})

# ---- 3. files made here ---------------------------------------------------

mixed <- data.frame(ID = c("a1", "b22", "", "a1"), X = c(1.5, NA, -2, 0),
                    TXT = c("one", "two words", "x", ""), Y = c(1, 2, 3, 40000),
                    stringsAsFactors = FALSE)

test_that("version 5 and 8 files are read, with any batch size and threads", {
  for (v8 in c(FALSE, TRUE)) {
    f <- make_xpt(mixed, v8 = v8, labels = c("Subject", "", "Some text", "Yy"),
                  formats = c("$CHAR", "", "", "DATE"))
    x <- xpt_chr(f, dates = FALSE, labels = FALSE)
    expect_identical(as.data.frame(x), mixed)
    for (b in c(1e-5, 1e-4, 64)) for (th in 1:2)
      expect_identical(xpt_chr(f, dates = FALSE, labels = FALSE, batch_mb = b,
                               nthreads = th), x)
    y <- fread_xpt(f)
    expect_s3_class(y$ID, "factor")
    expect_identical(levels(y$ID), c("", "a1", "b22"))
    expect_identical(attr(y$ID, "label"), "Subject")
    expect_null(attr(y$X, "label"))
    expect_identical(as.vector(unclass(y$Y)), mixed$Y - 3653)
    expect_s3_class(y$Y, "Date")
    expect_identical(sas_vars(f)$format, c("$CHAR", "", "", "DATE"))
    for (n in 0:5)
      expect_identical(as.data.frame(xpt_chr(f, n_max = n, dates = FALSE, labels = FALSE)),
                       mixed[seq_len(min(n, 4)), ])
  }
})

test_that("a large file is the same for one and two threads, and with readBin()", {
  n <- 30000
  set.seed(2)
  x <- list(round(rnorm(n), 1), sample(1000, n, TRUE) + 0)
  ids <- sprintf("id%04d", sample(3000, n, TRUE))
  tab <- function(v) {                       # one 8-byte row per value
    u <- unique(v)
    vapply(u, ibm_bytes, raw(8))[, match(v, u)]
  }
  rows <- rbind(tab(x[[1]]), matrix(charToRaw(paste(ids, collapse = "")), 6), tab(x[[2]]))
  f <- make_xpt(data.frame(A = 1, ID = "id0000", B = 1), rows = as.vector(rows))
  ref <- xpt_chr(f, nthreads = 1)
  expect_identical(as.list(ref), list(A = x[[1]], ID = ids, B = x[[2]]))
  for (b in c(0.03, 64)) expect_identical(xpt_chr(f, nthreads = 2, batch_mb = b), ref)
  old <- options(cdcanthro.sas_readbin = TRUE)
  on.exit(options(old))
  expect_identical(xpt_chr(f), ref)
  expect_identical(sas_vars(f)$name, c("A", "ID", "B"))
})

test_that("long names and labels in version 8 files are read", {
  d <- data.frame(a_rather_long_variable_name = 1:2 + 0, `_b` = c("x", "y"),
                  check.names = FALSE)
  lab <- paste(strrep("A long label. ", 10), "End")
  long <- function(name, items) c(hdr(name, "2    "), pad80(unlist(items)))
  v8 <- long("LABELV8", list(
    be(1, 2), be(27, 2), be(nchar(lab), 2), charToRaw(names(d)[1]), charToRaw(lab),
    be(2, 2), be(0, 2), be(3, 2), charToRaw("Two")))
  f <- make_xpt(d, v8 = TRUE, long = v8)
  x <- xpt_chr(f)
  expect_identical(names(x), c("a_rather_long_variable_name", "._b"))
  expect_identical(attr(x[[1]], "label"), lab)
  expect_identical(attr(x[[2]], "label"), "Two")
  expect_identical(as.vector(x[[2]]), c("x", "y"))
  v9 <- long("LABELV9", list(
    be(1, 2), be(0, 2), be(3, 2), be(6, 2), be(5, 2), charToRaw("OneDATE9.DATE9"),
    be(2, 2), be(0, 2), be(0, 2), be(0, 2), be(0, 2)))
  x <- xpt_chr(make_xpt(d, v8 = TRUE, long = v9))
  expect_s3_class(x[[1]], "Date")
  expect_identical(attr(x[[1]], "label"), "One")
  # a label for variable 3 of 2, and more labels than variables
  bad <- long("LABELV8", list(be(3, 2), be(0, 2), be(0, 2), be(1, 2), be(0, 2), be(0, 2)))
  expect_error(fread_xpt(make_xpt(d, v8 = TRUE, long = bad)), "corrupt file: a label")
  expect_error(fread_xpt(make_xpt(d, v8 = TRUE, long = c(hdr("LABELV8", "3    "), raw(80)))),
               "corrupt file: invalid number of labels")
})

test_that("padding is not read as rows, and real rows are not lost", {
  # Every row length to 170 and every remainder: numeric last, so blank rows
  # at the end are padding
  for (w in c(1:12, 60:75, 150:162)) for (n in c(0, 1, 3, 10, 11)) {
    d <- data.frame(S = rep(strrep("s", w), n), N = seq_len(n) + 0)
    f <- make_xpt(d, widths = c(w, 8))
    expect_identical(as.list(xpt_chr(f)), as.list(d), label = paste(w, n))
    expect_identical(attr(sas_vars(f), "rows"), n + 0, label = paste(w, n))
  }
  # Character only. A blank row that padding cannot explain is real.
  for (w in c(1, 7, 40, 79, 80, 81, 200)) for (k in c(0, 1, 5, 100)) {
    d <- data.frame(S = c(rep(strrep("s", w), 6), rep("", k)))
    n <- nrow(xpt_chr(make_xpt(d, widths = w)))
    lost <- 6 + k - n
    expect_true(lost >= 0 && lost * w < 80, label = paste(w, k, n))
    # version 8 files state the number of rows, so nothing is lost
    expect_identical(as.list(xpt_chr(make_xpt(d, v8 = TRUE, widths = w))), as.list(d))
  }
  # Blank rows before the end are always kept
  d <- data.frame(S = c("", "a", "", "", "b"))
  expect_identical(as.list(xpt_chr(make_xpt(d))), as.list(d))
})

test_that("only the first of several datasets is read, with a warning", {
  a <- data.frame(N = 1:50 + 0, S = "abc")
  for (v8 in c(FALSE, TRUE)) for (k in c(0, 1, 50)) for (w2 in c(3, 200)) {
    m <- list(make_member(a[seq_len(k), ], v8 = v8, widths = c(8, 3), name = "FIRST"),
              make_member(data.frame(Z = strrep("z", w2)), v8 = v8, name = "NEXT"))
    f <- make_xpt(members = m, v8 = v8)
    for (b in c(1e-4, 64)) {
      expect_warning(x <- xpt_chr(f, batch_mb = b), "more than one dataset.*FIRST")
      expect_identical(as.list(x), as.list(a[seq_len(k), ]))
    }
    expect_identical(attr(sas_vars(f), "rows"), k + 0)
  }
  # rows longer than the whole second dataset
  big <- data.frame(S = strrep("q", 5000))
  f <- make_xpt(members = list(make_member(big[c(1, 1), , drop = FALSE]),
                               make_member(a[1:2, ])))
  expect_warning(x <- xpt_chr(f), "more than one dataset")
  expect_identical(x$S, big$S[c(1, 1)])
  # n_max inside the first dataset: nothing after it is looked at
  f <- make_xpt(members = list(make_member(a), make_member(a)))
  expect_identical(nrow(suppressWarnings(xpt_chr(f, n_max = 5))), 5L)
})

test_that("VMS files, stated positions and duplicate names are handled", {
  expect_identical(as.data.frame(xpt_chr(make_xpt(mixed, nsize = 136), labels = FALSE)), mixed)
  # positions all 0, or nonsense: variables follow one another
  for (p in list(rep(0, 4), c(5, 5, 6, 6)))
    expect_identical(as.data.frame(xpt_chr(make_xpt(mixed, npos = p))), mixed)
  # positions that differ from the order listed, but fill the row
  d <- data.frame(A = 1, B = 2)
  row <- c(ibm_bytes(20), ibm_bytes(10))
  x <- fread_xpt(make_xpt(d, npos = c(8, 0), rows = row))
  expect_identical(c(x$A, x$B), c(10, 20))
  names(d) <- c("A", "A")
  expect_warning(x <- fread_xpt(make_xpt(d)), "made unique")
  expect_identical(names(x), c("A", "A_1"))
})

test_that("text is UTF-8 if valid, otherwise converted from Windows-1252", {
  d <- data.frame(S = I(list(as.raw(c(0x63, 0xe9)), charToRaw("\u00e9t\u00e9"), charToRaw("abc"))))
  for (fl in c(0, 10)) {
    x <- fread_xpt(make_xpt(d, widths = 6), factor_levels = fl)
    expect_identical(as.character(x$S), c("c\u00e9", "\u00e9t\u00e9", "abc"))
  }
  x <- fread_xpt(make_xpt(data.frame(N = 1), labels = "Poids (\u00e9)"))
  expect_identical(attr(x$N, "label"), "Poids (\u00e9)")
})

# ---- 4. arguments and damaged files ----------------------------------------

test_that("bad arguments and wrong kinds of file are errors", {
  f <- xpt_example()
  expect_error(fread_xpt("no-such-file.xpt"), "file not found")
  expect_error(fread_xpt(f, cols = "nope"), "not in file: nope")
  expect_error(fread_xpt(f, n_max = -1), "n_max")
  expect_error(fread_xpt(f, nthreads = 0), "nthreads")
  expect_error(fread_xpt(f, batch_mb = 0), "batch_mb")
  expect_error(fread_xpt(f, factor_levels = -1), "factor_levels")
  expect_identical(dim(fread_xpt(f, cols = character(0))), c(0L, 0L))
  expect_error(fread_xpt(xpt_fixture("DEMO_PUF.cpt")), "PROC CPORT")
  sas <- system.file("extdata", "nhanes_sample.sas7bdat", package = "cdcanthro")
  expect_error(fread_xpt(sas), "use fread_sas()", fixed = TRUE)
  expect_error(fread_sas(f), "use fread_xpt()", fixed = TRUE)
  e <- tempfile()
  file.create(e)
  expect_error(fread_xpt(e), "not a SAS transport file")
  writeLines("some text", e)
  expect_error(fread_xpt(e), "not a SAS transport file")
})

test_that("files damaged in targeted ways are errors", {
  b <- readBin(make_xpt(mixed), "raw", 1e5)
  go <- function(b) {
    f <- tempfile(fileext = ".xpt")
    writeBin(b, f)
    fread_xpt(f)
  }
  set <- function(at, x) { b[at + seq_along(x)] <- x; b }   # at: 0-based
  expect_identical(nrow(go(b)), 4L)
  ns <- 640                                   # first variable's description
  expect_error(go(set(ns, be(3, 2))), "corrupt file: unknown variable type")
  expect_error(go(set(ns + 4, be(0, 2))), "corrupt file: a variable has no width")
  expect_error(go(set(ns + 8, fixed("", 8))), "corrupt file: a variable has no name")
  for (w in c(1, 9, 200))
    expect_error(go(set(ns + 140 + 4, be(w, 2))), "corrupt file: a numeric variable")
  expect_error(go(set(560 + 54, charToRaw("9999"))), "corrupt file: invalid number of var")
  expect_error(go(set(560 + 54, charToRaw("00x4"))), "corrupt file: invalid number of var")
  expect_error(go(set(240 + 74, charToRaw("0999"))), "corrupt file: invalid size")
  # every header record must be there
  for (at in 80 * c(3, 4, 7, 15))
    expect_error(go(set(at + 20, charToRaw("XX"))), "corrupt file: the .* header is missing")
  # cut short: inside the headers, or inside a row
  for (n in c(80, 200, 700, 1200, 1279)) expect_error(go(b[seq_len(n)]), "corrupt file")
  start <- 80 * 16
  expect_error(go(b[seq_len(start + 30)]), "corrupt file: it ends in the middle of a row")
  # a version 8 file that claims more rows than it holds
  f <- readBin(make_xpt(mixed, v8 = TRUE), "raw", 1e5)
  at <- grepRaw("OBSV8", f) - 21
  f[at + 48 + 1:15] <- charToRaw(sprintf("%15d", 400L))
  expect_error(go(f), "corrupt file: the header claims 400 rows")
})

test_that("randomly damaged transport files never crash R", {
  skip_if_not_installed("callr")
  skip_if_not(testthat::is_checking() || identical(Sys.getenv("NOT_CRAN"), "true"),
              "needs the installed package")
  files <- c(xpt_example(), normalizePath(xpt_fixture("dates.xpt")),
             make_xpt(mixed, v8 = TRUE),
             make_xpt(members = list(make_member(mixed), make_member(mixed))))
  reps <- if (identical(Sys.getenv("NOT_CRAN"), "true")) 150 else 30
  tab <- callr::r(function(files, reps) {
    library(cdcanthro)
    data.table::setDTthreads(2)              # CRAN allows at most 2 threads
    set.seed(4)
    out <- character(0)
    for (src in files) for (i in seq_len(reps)) {
      b <- readBin(src, "raw", file.size(src))
      n <- sample(c(1, 2, 5, 20), 1)
      where <- if (i %% 2) sample(min(length(b), 3000), n, TRUE) else
        sample(length(b), n, TRUE)
      b[where] <- as.raw(sample(c(0:255, 48:57), n, TRUE))
      if (i %% 5 == 0) b <- b[seq_len(sample(length(b), 1))]
      f <- tempfile(fileext = ".xpt")
      writeBin(b, f)
      out <- c(out, tryCatch({
        x <- suppressWarnings(fread_xpt(f, factor_levels = 2))
        v <- suppressWarnings(sas_vars(f))
        if (inherits(x, "data.table") && nrow(x) == attr(v, "rows")) "ok" else "bad result"
      }, error = function(e)
        if (grepl("^corrupt file|not a SAS transport file", conditionMessage(e))) "error"
        else conditionMessage(e)))
      unlink(f)
    }
    table(out)
  }, list(files, reps))
  expect_true(all(names(tab) %in% c("ok", "error")), label = paste(names(tab), collapse = "; "))
  expect_identical(sum(tab), as.integer(4 * reps))
})

# ---- 5. looking for another dataset ------------------------------------------

test_that("C_xpt_member finds a header only where a record can start", {
  find <- function(b, first = 0, limit = as.numeric(length(b)))
    .Call(cdcanthro:::C_xpt_member, b, first, limit)
  h <- c(hdr("MEMBER"), hdr("DSCRPTR"))
  z <- rep(as.raw(0x20), 400)
  expect_identical(find(c(z, h, z)), 400)
  expect_identical(find(c(h, z)), 0)
  expect_identical(find(c(z, hdr("MEMBV8"), hdr("DSCPTV8"))), 400)
  expect_identical(find(c(z, h), limit = 400), -1)        # starts at the limit
  expect_identical(find(c(z, h), first = 7), -1)          # not on a record
  expect_identical(find(c(z[1:7], h), first = 7), 7)
  expect_identical(find(c(z, h)[1:559]), -1)              # cut short
  expect_identical(find(c(z, h[1:80], z)), -1)            # no DSCRPTR record
  expect_identical(find(raw(0)), -1)
  expect_identical(find(h, first = 1e6), -1)
  for (x in list(-1, NA_real_, NaN, Inf, 1L, c(0, 0), "0")) {
    expect_error(find(h, first = x), "internal error")
    expect_error(find(h, limit = x), "internal error")
  }
  expect_error(find(1:10), "internal error")
})

# ---- 6. zip files -------------------------------------------------------------

# A zip file, without compression. `files`: named list of raw vectors
crc32 <- function(b, crc = 0) .Call(cdcanthro:::C_xpt_crc32, b, crc)
make_zip <- function(files, sums = vapply(files, crc32, 0), comment = "") {
  le <- function(x, size) rev(be(x, size))
  body <- dir <- raw(0)
  for (k in seq_along(files)) {
    nm <- charToRaw(names(files)[k])
    n <- length(files[[k]])
    info <- c(le(20, 2), raw(2 + 2 + 2), le(0x21, 2), le(sums[k], 4), le(n, 4),
              le(n, 4), le(length(nm), 2), raw(2))
    dir <- c(dir, charToRaw("PK"), as.raw(1:2), le(20, 2), info, raw(2 + 2 + 2 + 4),
             le(length(body), 4), nm)
    body <- c(body, charToRaw("PK"), as.raw(3:4), info, nm, files[[k]])
  }
  k <- length(files)
  f <- tempfile(fileext = ".zip")
  writeBin(c(body, dir, charToRaw("PK"), as.raw(5:6), raw(4), le(k, 2), le(k, 2),
             le(length(dir), 4), le(length(body), 4), le(nchar(comment), 2),
             charToRaw(comment)), f)
  f
}
raw_file <- function(f) readBin(f, "raw", file.size(f))

test_that("C_xpt_crc32 gives the standard checksum", {
  x <- charToRaw("123456789")                 # the usual test value
  expect_identical(crc32(x), 3421780262)      # 0xCBF43926
  expect_identical(crc32(x[5:9], crc32(x[1:4])), 3421780262)
  expect_identical(crc32(raw(0)), 0)
  for (bad in list(-1, 2^32, NA_real_, NaN, 1L, c(0, 0)))
    expect_error(crc32(x, bad), "internal error")
  expect_error(crc32(1:3), "internal error")
})

test_that("a zipped transport file is read like the file itself", {
  # Made with zip 3.0 (compressed), with the extra file that macOS adds
  z <- xpt_fixture("dates.zip")
  f <- xpt_fixture("dates.xpt")
  before <- list.files(tempdir())
  expect_identical(fread_xpt(z), fread_xpt(f))
  expect_identical(fread_xpt(z, cols = names(fread_xpt(f))[1], n_max = 1),
                   fread_xpt(f, cols = names(fread_xpt(f))[1], n_max = 1))
  expect_identical(sas_vars(z), sas_vars(f))
  # Recognized by its contents, whatever its name
  other <- tempfile(fileext = ".xpt")
  file.copy(z, other)
  expect_identical(fread_xpt(other), fread_xpt(f))
  unlink(other)
  expect_identical(list.files(tempdir()), before)      # nothing left behind

  b <- raw_file(xpt_example())
  d <- fread_xpt(xpt_example())
  expect_identical(fread_xpt(make_zip(list("a.xpt" = b))), d)
  expect_identical(fread_xpt(make_zip(list("a.xpt" = b), comment = "PK and more")), d)
  expect_identical(fread_xpt(make_zip(list("readme.txt" = b[1:9], "a folder/A.XPT" = b,
                                           "__MACOSX/a folder/._A.XPT" = b[1:50]))), d)
})

test_that("member chooses one of several files in a zip file, or all of them", {
  b1 <- raw_file(xpt_example())
  b2 <- raw_file(xpt_fixture("dates.xpt"))
  b3 <- raw_file(xpt_fixture("SSHSV1_A.xpt"))
  d1 <- fread_xpt(xpt_example())
  d2 <- fread_xpt(xpt_fixture("dates.xpt"))
  d3 <- fread_xpt(xpt_fixture("SSHSV1_A.xpt"))
  z <- make_zip(list("readme.txt" = b1[1:9], "nhanes/BMX_D.XPT" = b1, "dates.xpt" = b2,
                     "all.xpt" = b3, "__MACOSX/._dates.xpt" = b1[1:50]))
  before <- list.files(tempdir(), "^xpt_")

  # No member: an error that names the files
  expect_error(fread_xpt(z), "3 .xpt files: nhanes/BMX_D.XPT, dates.xpt, all.xpt. Use the 'member'",
               fixed = TRUE)
  expect_error(sas_vars(z), "3 .xpt files", fixed = TRUE)
  # One: with or without folder and extension, in upper or lower case
  for (m in c("nhanes/BMX_D.XPT", "BMX_D.XPT", "bmx_d.xpt", "BMX_D", "bmx_d"))
    expect_identical(fread_xpt(z, member = m), d1)
  expect_identical(fread_xpt(z, member = "dates.xpt"), d2)
  expect_identical(fread_xpt(z, member = "dates", n_max = 1, cols = names(d2)[2]),
                   fread_xpt(xpt_fixture("dates.xpt"), n_max = 1, cols = names(d2)[2]))
  expect_identical(sas_vars(z, member = "dates"), sas_vars(xpt_fixture("dates.xpt")))
  # All: a named list
  expect_identical(fread_xpt(z, member = "all"), list(BMX_D = d1, dates = d2, all = d3))
  expect_identical(fread_xpt(z, member = "all", n_max = 2, factor_levels = 0)$BMX_D,
                   fread_xpt(xpt_example(), n_max = 2, factor_levels = 0))
  expect_identical(sas_vars(z, member = "all")$BMX_D, sas_vars(xpt_example()))
  # The results are ordinary data.tables: := adds a column without a warning
  l <- fread_xpt(z, member = "all")
  expect_silent(l$dates[, new := 1L])
  expect_identical(names(l$dates), c(names(d2), "new"))
  # A file called all.xpt
  expect_identical(fread_xpt(z, member = "all.xpt"), d3)

  # Not there, or not clear which
  expect_error(fread_xpt(z, member = "demo"),
               "which holds: nhanes/BMX_D.XPT, dates.xpt, all.xpt", fixed = TRUE)
  expect_error(fread_xpt(z, member = "readme.txt"), "is not in")
  z2 <- make_zip(list("a/demo.xpt" = b1, "b/demo.xpt" = b2, "DEMO.XPT" = b3))
  expect_error(fread_xpt(z2, member = "demo"), "fits more than one file.*a/demo.xpt, b/demo.xpt")
  expect_identical(fread_xpt(z2, member = "b/demo.xpt"), d2)
  expect_identical(fread_xpt(z2, member = "DEMO.XPT"), d3)
  expect_identical(fread_xpt(z2, member = "all"),
                   list("a/demo" = d1, "b/demo" = d2, DEMO = d3)[1:3])
  # A zip file with one: member is not needed, and "all" does not give a list
  z1 <- xpt_fixture("dates.zip")
  expect_identical(fread_xpt(z1, member = "all"), d2)
  expect_identical(fread_xpt(z1, member = "dates"), d2)
  expect_error(fread_xpt(z1, member = "demo"), "is not in")
  # Not a zip file
  expect_identical(fread_xpt(xpt_example(), member = "all"), d1)
  expect_error(fread_xpt(xpt_example(), member = "demo"), "'member' is for zip files")
  for (bad in list(1, NA_character_, "", c("dates", "all"), character(0), TRUE)) {
    expect_error(fread_xpt(z, member = bad), "'member' must be")
    expect_error(sas_vars(z, member = bad), "'member' must be")
  }

  # An error in one file stops, and says which; the others can still be read
  expect_error(fread_xpt(z, member = "all", cols = names(d2)[1]),
               "in 'nhanes/BMX_D.XPT': Column(s) not in file", fixed = TRUE)
  z3 <- make_zip(list("a.xpt" = b1, "b.xpt" = b2), sums = c(crc32(b1), 5))
  expect_error(fread_xpt(z3, member = "all"), "b.xpt': the data in it are damaged")
  expect_error(fread_xpt(z3, member = "b"), "wrong size or checksum")
  expect_identical(fread_xpt(z3, member = "a"), d1)
  expect_error(fread_xpt(make_zip(list("a.xpt" = b1, "a.xpt" = b2)), member = "a"),
               "two files named a.xpt")
  # A damaged file name: files could be missed or get the wrong name
  x <- raw_file(z)
  at <- grepRaw("dates.xpt", x, all = TRUE)[1:2]       # before the data, directory
  for (k in at) for (j in c(0, 8)) {
    y <- x
    y[k + j] <- charToRaw("q")
    writeBin(y, z3)
    expect_error(fread_xpt(z3, member = "all"), "its list of files is damaged")
  }
  expect_identical(list.files(tempdir(), "^xpt_"), before)
})

test_that("a blank at the end of a file name in a zip file does not matter", {
  # CDC's BRFSS zip files hold "LLCP2025.XPT "
  b <- raw_file(xpt_example())
  b2 <- raw_file(xpt_fixture("dates.xpt"))
  d <- fread_xpt(xpt_example())
  z <- make_zip(list("LLCP2025.XPT " = b))
  expect_identical(fread_xpt(z), d)
  expect_identical(sas_vars(z), sas_vars(xpt_example()))
  z <- make_zip(list("LLCP2025.XPT " = b, "dates.xpt" = b2))
  for (m in c("LLCP2025.XPT ", "LLCP2025.XPT", "LLCP2025", "llcp2025"))
    expect_identical(fread_xpt(z, member = m), d)
  expect_identical(names(fread_xpt(z, member = "all")), c("LLCP2025", "dates"))
  # Unless trailing = FALSE
  expect_identical(fread_xpt(z, trailing = FALSE), fread_xpt(xpt_fixture("dates.xpt")))
  expect_error(fread_xpt(z, member = "LLCP2025", trailing = FALSE), "is not in")
  z <- make_zip(list("LLCP2025.XPT " = b))
  expect_error(fread_xpt(z, trailing = FALSE), "no .xpt file.*use trailing = TRUE")
  expect_error(sas_vars(z, trailing = FALSE), "no .xpt file.*use trailing = TRUE")
})

test_that("a blank at the end of the name of a file does not matter", {
  dir <- tempfile("blank")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  p <- function(...) file.path(dir, ...)
  d <- fread_xpt(xpt_example())
  file.copy(xpt_example(), p("a.XPT "))
  skip_if_not("a.XPT " %in% list.files(dir), "file names cannot end in a blank here")
  skip_if(file.exists(p("a.XPT")), "blanks at the end of a file name are ignored here")

  expect_identical(fread_xpt(p("a.XPT")), d)
  expect_identical(fread_xpt(p("a.XPT  ")), d)
  expect_identical(sas_vars(p("a.XPT")), sas_vars(xpt_example()))
  old <- setwd(dir)                           # a name without a folder
  expect_identical(tryCatch(fread_xpt("a.XPT"), finally = setwd(old)), d)
  # trailing = FALSE: only the exact name
  expect_error(fread_xpt(p("a.XPT"), trailing = FALSE),
               "file not found.*a.XPT '.*use trailing = TRUE")
  expect_error(sas_vars(p("a.XPT"), trailing = FALSE), "file not found")
  expect_identical(fread_xpt(p("a.XPT "), trailing = FALSE), d)
  # A file with the exact name is used first
  file.copy(xpt_fixture("dates.xpt"), p("a.XPT"))
  expect_identical(fread_xpt(p("a.XPT")), fread_xpt(xpt_fixture("dates.xpt")))
  expect_identical(fread_xpt(p("a.XPT ")), d)
  # Not clear which
  expect_error(fread_xpt(p("a.XPT   ")), "There are 2 files")
  # A blank in the name given, but not in that of the file; zip files; folders
  file.copy(xpt_example(), p("b.xpt"))
  expect_identical(fread_xpt(p("b.xpt ")), d)
  expect_error(fread_xpt(p("b.xpt "), trailing = FALSE), "file not found")
  file.copy(xpt_fixture("dates.zip"), p("c.zip "))
  expect_identical(fread_xpt(p("c.zip")), fread_xpt(xpt_fixture("dates.xpt")))
  dir.create(p("d.xpt "))
  for (f in c("d.xpt", "none.xpt", " ", ""))
    for (t in c(TRUE, FALSE)) expect_error(fread_xpt(p(f), trailing = t), "file not found")
  expect_error(fread_xpt("", trailing = TRUE), "file not found")
})

test_that("trailing must be TRUE or FALSE", {
  for (bad in list(NULL, NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(fread_xpt(xpt_example(), trailing = bad), "'trailing' must be")
    expect_error(sas_vars(xpt_example(), trailing = bad), "'trailing' must be")
  }
  expect_error(fread_xpt(1), "'file' must be")
  expect_error(fread_xpt(c("a", "b")), "'file' must be")
  expect_identical(fread_xpt(xpt_example(), trailing = FALSE), fread_xpt(xpt_example()))
})

test_that("zip files that cannot be read correctly are errors", {
  b <- raw_file(xpt_example())
  before <- list.files(tempdir(), "^xpt_")
  expect_error(fread_xpt(make_zip(list("a.sas7bdat" = b))),
               "no .xpt file (a.sas7bdat)", fixed = TRUE)
  expect_error(sas_vars(make_zip(list("a.csv" = b))), "no .xpt file", fixed = TRUE)
  # Messages name the zip file, not the temporary one
  z <- make_zip(list("a.xpt" = raw_file(xpt_fixture("DEMO_PUF.cpt"))))
  expect_error(fread_xpt(z), paste0("'", z, "' was made with PROC CPORT"), fixed = TRUE)
  z <- make_zip(list("a.xpt" = raw_file(make_xpt(members = list(
    make_member(mixed), make_member(mixed))))))
  expect_warning(fread_xpt(z), paste0("'", basename(z), "' holds more than one dataset"),
                 fixed = TRUE)

  # A changed value: R's unzip() gives no error or warning
  z <- make_zip(list("a.xpt" = b))
  x <- raw_file(z)
  x[20000] <- xor(x[20000], as.raw(1))
  writeBin(x, z)
  expect_error(fread_xpt(z), "wrong size or checksum")
  expect_error(sas_vars(z), "wrong size or checksum")
  # Cut short
  for (n in c(4, 1000, length(x) - 30, length(x) - 1)) {
    writeBin(x[seq_len(n)], z)
    expect_error(fread_xpt(z), "cannot unzip")
  }
  # Damaged anywhere: an error, or the right result
  d <- fread_xpt(xpt_fixture("dates.xpt"))
  good <- raw_file(xpt_fixture("dates.zip"))
  set.seed(5)
  ok <- vapply(seq_len(300), function(i) {
    x <- good
    x[sample(length(x), 1)] <- as.raw(sample(0:255, 1))
    writeBin(x, z)
    tryCatch(identical(fread_xpt(z), d), error = function(e)
      grepl("cannot unzip|not a SAS transport file|holds 2 .xpt files", conditionMessage(e)))
  }, NA)
  expect_true(all(ok))
  expect_identical(list.files(tempdir(), "^xpt_"), before)
})

# ---- 7. haven ---------------------------------------------------------------

test_that("fread_xpt() agrees with haven::read_xpt()", {
  skip_if_not_installed("haven")
  same <- function(f) {
    h <- suppressWarnings(haven::read_xpt(f))
    x <- suppressWarnings(xpt_chr(f))
    expect_identical(names(x), names(h))
    for (k in names(h)) {
      a <- h[[k]]
      a[is.na(a)] <- NA                          # tagged missing values
      expect_identical(as.vector(unclass(x[[k]])), as.vector(unclass(a)), label = k)
      expect_identical(inherits(x[[k]], "Date"), inherits(a, "Date"))
      expect_identical(attr(x[[k]], "label"), attr(h[[k]], "label"))
    }
  }
  for (f in c("SSHSV1_A.xpt", "paxraw_d_short.xpt", "dates.xpt")) same(xpt_fixture(f))
  same(xpt_example())
  set.seed(5)
  n <- 3000
  d <- data.frame(num = c(rnorm(n - 3), NA, 0, 1e70),
                  big = round(rnorm(n) * 1e12),
                  day = as.Date("2020-02-29") + sample(9999, n, TRUE),
                  time = as.POSIXct("2020-01-01", tz = "UTC") + sample(1e8, n),
                  s = sample(c("", "a", "h\u00e9llo", "some longer text"), n, TRUE),
                  id = sprintf("%06d", sample(n)))
  attr(d$num, "label") <- "A number"
  f <- tempfile(fileext = ".xpt")
  for (v in c(5, 8)) {
    haven::write_xpt(d, f, version = v, name = "TEST")
    same(f)
  }
})
