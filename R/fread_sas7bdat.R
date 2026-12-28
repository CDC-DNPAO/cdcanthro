# fread_sas(): fast read of SAS data -- reads a SAS data file (.sas7bdat)
# into a data.table. The name follows data.table's fread() ("fast read").
# sas_vars(): list a file's variables without reading any data.
#
# The file format is not published by SAS; this follows the layout used by
# the ReadStat C library (which haven uses), the Parso Java library and
# pandas. A file is a header followed by pages of equal size:
#   - metadata pages hold "subheaders" describing the variables (names,
#     offsets within a row, widths, types, formats, labels) and the rows
#     (row length, number of rows);
#   - data pages hold rows of fixed length, one after another;
#   - "mix" pages hold subheaders followed by rows.
#
# How the work is split:
#   R (this file)        reads the header and the metadata, checks that they
#                        are consistent, and works out where the rows are on
#                        each page.
#   C++ (sas7bdat.cpp)   reads the pages from the file in batches (several
#                        threads at once; on Windows R's readBin() is used),
#                        and decodes the selected variables from every row of
#                        a batch, after checking again that every row and
#                        variable it reads lies inside the batch. Numeric
#                        variables (and text read as factors) are decoded by
#                        several threads; other character variables on R's
#                        main thread only, because R's string table is not
#                        thread-safe.
# haven decodes a file one value at a time through callbacks; decoding whole
# pages at once is what makes this faster (about 5x for numeric data on one
# thread).
#
# Threads: nthreads defaults to data.table's setting, as elsewhere in
# cdcanthro, so setDTthreads() and OMP_THREAD_LIMIT apply. The result is
# identical for any number of threads. For tests, setting the option
# cdcanthro.sas_readbin = TRUE makes macOS and Linux read pages with readBin()
# as on Windows, so both ways of reading can be tested on one machine.
#
# Supported: files from any platform: 32- and 64-bit, little- and
# big-endian, numeric variables of any length (the usual 8 bytes, or 2-7
# bytes set by a SAS LENGTH statement), mix pages, deleted rows (dropped),
# amended metadata pages at the end of the file, and compressed files
# (COMPRESS=CHAR, RLE, and COMPRESS=BINARY, RDC; see sb_batch_compressed()
# and C_sas7bdat_inflate in src/sas7bdat.cpp).
# Not supported: rows stored inside subheaders of uncompressed files, and
# anything in a compressed file that the open-source readers decode
# differently or that is unusual (moved or deleted rows, among others). These
# are detected, and the file is read with haven::read_sas() if fallback =
# TRUE and haven is installed; otherwise there is an error.
#
# Corrupt files: every count, offset and length taken from the file is
# checked before it is used, and a value that does not fit gives an error
# starting "corrupt file:". The C++ code repeats the checks that protect
# memory, so a bad file gives an R error, never a crash.
#
# Differences from haven::read_sas():
#   - SAS special missing values (.A to .Z, ._) all become NA (haven keeps
#     them as tagged NAs).
#   - Deleted rows are dropped (as current ReadStat does; haven 2.5.x and
#     earlier return them).
#   - Value labels from a format catalog (.sas7bcat) are not read.
#   - The result is a data.table, not a tibble.
#
# Dates and times follow haven's rules: a numeric variable whose SAS format
# is a date format becomes Date, a datetime format POSIXct (UTC), and a time
# format an "hms"/"difftime" vector of seconds.
#
# Factors: character variables with at most factor_levels (default 10) distinct
# values become factors; factor_levels = 0 keeps all of them as character. The number is not stored in the file, so
# the C++ code starts every character variable as factor codes and switches
# it to character if one value too many turns up. Levels are sorted here at
# the end (byte order, as sort(method = "radix")), and the codes renumbered.
#
# Variable names: SAS names that are not syntactic R names get a leading
# "." (see sb_r_names()): names starting with "_" (e.g. _TYPE_ -> ._TYPE_)
# and R's reserved words (e.g. if -> .if, NA -> .NA). `cols` accepts either
# the SAS name or the R name. sas_vars() lists the names as stored in
# the file.

fread_sas <- function(file, cols = NULL, n_max = Inf, dates = TRUE,
                      labels = TRUE, batch_mb = 64, fallback = TRUE,
                      nthreads = data.table::getDTthreads(),
                      factor_levels = 10) {
  sb_check_args(file, cols, n_max, dates, labels, batch_mb, fallback, nthreads,
                factor_levels)
  factor_levels <- as.integer(factor_levels)
  m <- sb_meta(file)
  v <- m$vars
  sel <- sb_match_cols(cols, v$name)
  if (!is.null(m$unsupported))
    return(sb_fallback(file, v$name[sel], n_max, m$unsupported, fallback, factor_levels,
                       dates, labels))
  if (!length(sel)) return(data.table())
  N <- min(m$n_live, n_max)
  pages_per_batch <- max(1, floor(batch_mb * 2^20 / m$page_size))

  r <- sb_read_pages(file, m, sel, N, pages_per_batch, as.integer(nthreads),
                     factor_levels)
  if (!is.null(r$unsupported))
    return(sb_fallback(file, v$name[sel], n_max,
                       if (isTRUE(r$unsupported)) "stores rows inside subheaders"
                       else r$unsupported, fallback, factor_levels, dates, labels))
  if (r$n < N)
    stop("corrupt file: found ", r$n, " rows but the header says ", N,
         call. = FALSE)

  sb_result(r$cols, v, sel, dates, labels)
}

# The data.table returned by fread_sas() and fread_xpt(): decoded vectors `res`
# get their dates, labels and names. (v: the variables in the file; sel: the
# rows of v that were read.)
sb_result <- function(res, v, sel, dates, labels) {
  for (k in seq_along(sel)) {
    j <- sel[k]
    x <- res[[k]]
    if (is.factor(x)) {
      if (labels && nzchar(v$label[j])) setattr(x, "label", v$label[j])
      next
    } else if (dates && is.numeric(x)) {
      x <- sb_as_date(x, v$format[j])
    }
    # setattr(), as attr<- would copy the column. This is safe: the column was made
    # by this read, and nothing else refers to it.
    if (labels && nzchar(v$label[j])) setattr(x, "label", v$label[j])
    res[[k]] <- x
  }
  names(res) <- sb_r_names(v$name[sel])
  setDT(res)
  res
}

sas_vars <- function(file, member = NULL, trailing = TRUE) {
  file <- xpt_find(file, trailing)
  sb_check_args(file)
  xpt_check_member(file, member)
  if (xpt_is(file)) return(xpt_vars(file))      # a transport file (.xpt)
  if (xpt_is_zip(file)) return(xpt_zip(file, member, trailing, xpt_vars))
  m <- sb_meta(file)
  v <- m$vars[, c("name", "type", "width", "format", "label")]
  attr(v, "rows") <- m$n_live
  attr(v, "encoding") <- m$encoding
  attr(v, "compression") <- if (is.null(m$compression)) "none" else m$compression
  if (!is.null(m$unsupported)) attr(v, "unsupported") <- m$unsupported
  v
}

# ---- variable names -----------------------------------------------------

# R names for SAS variable names. SAS allows names that are not syntactic in
# R: names starting with "_" (e.g. _TYPE_ and _FREQ_ from PROC MEANS) and
# names that are R's reserved words (see ?Reserved). These get a leading
# ".": _TYPE_ -> ._TYPE_, if -> .if. Reserved words are case-sensitive in R,
# so "If" or "na" are left alone. No clash is possible: SAS names cannot
# start with ".".
sb_reserved <- c("if", "else", "repeat", "while", "function", "for", "next",
                 "break", "in", "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA",
                 "NA_integer_", "NA_real_", "NA_character_", "NA_complex_")

sb_r_names <- function(x) {
  i <- startsWith(x, "_") | x %in% sb_reserved
  x[i] <- paste0(".", x[i])
  x
}

# Positions in `sas_names` of the variables in `cols` (all if NULL). Each
# name may be given as the SAS name or as the R name from sb_r_names().
# SAS does not treat the years 4000 and 8000 as leap years, so from 1 March 4000
# its dates are a day behind R's, and from 1 March 8000 two days. This matters
# for 31DEC9999, often used for "no end date". `day` is 1 for dates and 86400 for
# datetimes. The two numbers are the SAS dates of 1 March 4000 and 1 March 8000.
sb_sas_leap <- function(x, day) {
  if (suppressWarnings(max(x, na.rm = TRUE)) < 745154 * day) return(x)
  x + day * ((x >= 745154 * day) + (x >= 2206123 * day))
}

sb_match_cols <- function(cols, sas_names) {
  if (is.null(cols)) return(seq_along(sas_names))
  sel <- match(cols, sas_names)
  miss <- is.na(sel)
  sel[miss] <- match(cols[miss], sb_r_names(sas_names))
  if (anyNA(sel))
    stop("Column(s) not in file: ", paste(cols[is.na(sel)], collapse = ", "),
         call. = FALSE)
  if (anyDuplicated(sel))
    stop("'cols' names the same variable twice: ",
         paste(cols[sel %in% sel[duplicated(sel)]], collapse = ", "),
         call. = FALSE)
  sel
}

# ---- arguments ----------------------------------------------------------

sb_check_args <- function(file, cols = NULL, n_max = Inf, dates = TRUE,
                          labels = TRUE, batch_mb = 64, fallback = TRUE,
                          nthreads = 1L, factor_levels = 0) {
  if (!is.character(file) || length(file) != 1L || is.na(file))
    stop("'file' must be a single file path", call. = FALSE)
  if (!file.exists(file) || dir.exists(file))
    stop("file not found: ", file, call. = FALSE)
  if (!is.null(cols) && (!is.character(cols) || anyNA(cols) || anyDuplicated(cols)))
    stop("'cols' must be NULL or a character vector of distinct names",
         call. = FALSE)
  if (!is.numeric(n_max) || length(n_max) != 1L || is.na(n_max) || n_max < 0)
    stop("'n_max' must be a single number >= 0", call. = FALSE)
  for (a in c("dates", "labels", "fallback")) {
    x <- get(a)
    if (!is.logical(x) || length(x) != 1L || is.na(x))
      stop("'", a, "' must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(batch_mb) || length(batch_mb) != 1L || !is.finite(batch_mb) ||
      batch_mb <= 0)
    stop("'batch_mb' must be a positive number", call. = FALSE)
  if (!is.numeric(nthreads) || length(nthreads) != 1L || is.na(nthreads) ||
      nthreads < 1 || nthreads > .Machine$integer.max)
    stop("'nthreads' must be a single number >= 1", call. = FALSE)
  if (!is.numeric(factor_levels) || length(factor_levels) != 1L || is.na(factor_levels) ||
      factor_levels < 0 || factor_levels > 10000)
    stop("'factor_levels' must be a single number from 0 to 10000", call. = FALSE)
  invisible(TRUE)
}

# ---- data pages -----------------------------------------------------------

# Read the whole file in batches of pages and decode the selected variables.
# The result vectors are made once (N rows) and the C++ code fills them in
# place, batch by batch (see the note on `out` in src/sas7bdat.cpp).
# Pages are read in C (several threads, pread()) except on Windows, or when
# the option cdcanthro.sas_readbin is TRUE, where R's readBin() reads them.
sb_read_pages <- function(file, m, sel, N, pages_per_batch, nthreads,
                          factor_levels = 0L) {
  v <- m$vars
  b <- sb_buffers(v, sel, N, factor_levels)
  out <- b$out; lev <- b$lev; nlev <- b$nlev; seen_text <- b$seen_text
  factor_levels <- b$factor_levels
  if (N == 0) return(list(cols = out, n = 0))
  rd <- sb_reader(file)
  on.exit(rd$close())
  filled <- 0
  seen <- 0        # rows passed so far, deleted ones included (for mix pages)
  p <- 0
  comp <- !is.null(m$compression)
  if (comp) {
    # Compressed: decompressed batches are larger than the pages they come
    # from, so read fewer pages at a time. When all rows are wanted, every
    # page is checked, so that the rows found can be compared with the count
    # in the header (any difference: hand the file to haven).
    pages_per_batch <- max(1, pages_per_batch %/% 4)
    rows_per_vpage <- as.integer(max(1, floor(2^20 / m$row_len)))
    check_all <- N == m$n_live
    started <- FALSE
    found <- 0
  }
  while (p < m$page_count && (filled < N || (comp && check_all))) {
    np <- min(pages_per_batch, m$page_count - p)
    at <- m$hdr_len + p * m$page_size
    P <- rd$read(at, np * m$page_size, nthreads)
    r <- if (comp)
      sb_batch_compressed(P, m, sel, N - filled, out, filled, nthreads, lev,
                          nlev, factor_levels, started, rows_per_vpage,
                          seen_text)
    else
      sb_batch(P, np, m, sel, seen, N - filled, out, filled, nthreads,
               lev, nlev, factor_levels, seen_text)
    if (!is.null(r$unsupported)) return(list(unsupported = r$unsupported))
    if (comp) {
      started <- r$started
      found <- found + r$n_found
    }
    seen <- seen + r$n_all
    filled <- filled + r$n
    p <- p + np
  }
  if (comp && (filled < N || (check_all && found != m$n_rows)))
    return(list(unsupported = paste0(
      "a compressed file in which ", format(found, big.mark = ","),
      " rows were found but the header says ",
      format(m$n_rows, big.mark = ","))))
  if (filled < N) return(list(cols = out, n = filled))   # an error, later
  list(cols = sb_finish(out, v, sel, factor_levels, lev, nlev, seen_text,
                        m$encoding, nthreads), n = filled)
}

# What sb_read_pages() and xpt_read() need for N rows of the variables `sel`,
# all filled in place by C_sas7bdat_decode() in src/sas7bdat.cpp:
#   out         the vectors to return (text is read as codes)
#   lev, nlev   tables of the distinct values of factors (see "Factors" there)
#   seen_text   distinct values of the other character variables, so that a
#               value that repeats (an ID on many rows) is made into an R
#               string only once (see "Repeated text" there)
# A file cannot have more values than rows, hence the new factor_levels.
sb_buffers <- function(v, sel, N, factor_levels) {
  factor_levels <- as.integer(min(factor_levels, N))
  list(out = lapply(sel, function(j)
         if (v$type[j] == "double") numeric(N)
         else if (N > 0) integer(N) else character(N)),
       lev = lapply(sel, function(j) if (v$type[j] != "double" && factor_levels > 0L)
         raw(as.numeric(factor_levels) * v$width[j])),
       nlev = integer(length(sel)),
       seen_text = vector("list", length(sel)),
       factor_levels = factor_levels)
}

# Open a file for reading blocks of bytes: read(at, n) returns the n bytes
# from 0-based position `at`. In C (several threads, pread()) except on
# Windows, or when the option cdcanthro.sas_readbin is TRUE, where R's
# readBin() is used. Call close() when done.
sb_reader <- function(file) {
  if (.Platform$OS.type != "windows" && !isTRUE(getOption("cdcanthro.sas_readbin"))) {
    path <- normalizePath(file, mustWork = TRUE)
    return(list(
      read = function(at, n, nthreads = 1L)
        .Call(C_sas7bdat_pread, path, as.double(at), as.double(n), nthreads),
      close = function() NULL))
  }
  con <- file(file, "rb")
  list(
    read = function(at, n, nthreads = 1L) {
      seek(con, at)
      b <- readBin(con, "raw", n)
      if (length(b) < n) sb_corrupt("it ends in the middle of a page")
      b
    },
    close = function() close(con))
}

# Strings marked "bytes" (not ASCII), from the file's encoding to UTF-8.
# Transport files do not name their encoding ("unknown"): text that is valid
# UTF-8 is taken to be that, and the rest Windows-1252, SAS's usual one.
sb_utf8 <- function(s, encoding) {
  i <- which(Encoding(s) == "bytes")
  if (encoding == "unknown" && length(i)) {
    ok <- validUTF8(`Encoding<-`(s[i], "UTF-8"))
    x <- s[i[ok]]
    Encoding(x) <- "UTF-8"
    s[i[ok]] <- x
    i <- i[!ok]
    encoding <- "WINDOWS-1252"
  }
  if (length(i)) s[i] <- iconv(s[i], encoding, "UTF-8", sub = "?")
  s
}

# After the last batch: turn codes into strings, and make factors.
sb_finish <- function(out, v, sel, factor_levels, lev, nlev, seen_text, encoding,
                      nthreads) {
  # Text: codes become strings, here in the same list `out`. A variable with
  # mostly different values is a character vector already.
  text <- v$type[sel] != "double" & (factor_levels == 0L | nlev < 0L)
  for (k in which(text)) {
    if (is.integer(out[[k]])) {
      s <- seen_text[[k]]                   # list(slots, strings, count)
      .Call(C_sas7bdat_text, out, k, sb_utf8(s[[2L]][seq_len(s[[3L]])], encoding))
      seen_text[k] <- list(NULL)
    }
  }
  if (factor_levels > 0L) {
    # Factors: make the levels, then renumber.
    maps <- levs <- vector("list", length(sel))
    for (k in which(vapply(out, is.integer, NA))) {
      s <- sb_utf8(.Call(C_sas7bdat_levels, lev[[k]], nlev[k],
                         as.integer(v$width[sel[k]])), encoding)
      levs[[k]] <- sort(unique(s), method = "radix")
      maps[[k]] <- match(s, levs[[k]])
    }
    .Call(C_sas7bdat_recode, out, maps, nthreads)
    for (k in seq_along(out)) if (!is.null(levs[[k]])) {
      setattr(out[[k]], "levels", levs[[k]])
      setattr(out[[k]], "class", "factor")
    }
  }
  # Text made row by row, not yet converted (the rest is ASCII or UTF-8)
  for (k in which(text & vapply(seen_text, is.logical, NA)))
    out[[k]] <- sb_utf8(out[[k]], encoding)
  out
}

# Work out where the rows are on each page of a batch, then decode them in C.
sb_batch <- function(P, np, m, sel, seen, max_rows, out, out_start,
                     nthreads = 1L, lev = vector("list", length(sel)),
                     nlev = integer(length(sel)), factor_levels = 0L,
                     seen_text = vector("list", length(sel))) {
  e <- m$endian
  ps <- m$page_size
  pos <- (seq_len(np) - 1) * ps            # 0-based start of each page in P
  u16 <- function(o) {
    b <- P[as.vector(outer(c(1, 2), pos + o, "+"))]
    readBin(b, "integer", n = np, size = 2L, signed = FALSE, endian = e)
  }
  ty <- u16(m$boff)                        # page type
  bc <- u16(m$boff + 2)                    # block count (rows on data pages)
  sc <- u16(m$boff + 4)                    # subheader count
  kind <- bitwAnd(ty, 0x0F00L)
  data <- kind == 0x0100L
  skip <- sb_skip_page(ty)
  mix  <- kind == 0x0200L & !skip
  meta <- !data & !mix & !skip

  # Rows stored inside subheaders are not decoded here (hand over to haven).
  for (i in which((mix | meta) & sc > 0L))
    if (sb_row_subheaders(P[pos[i] + seq_len(ps)], sc[i], m))
      return(list(unsupported = TRUE))

  nr <- integer(np)
  st <- rep(m$phdr, np)
  nr[data] <- bc[data]
  for (i in which(mix)) {
    s0 <- m$phdr + sc[i] * m$ptr_size
    st[i] <- s0 + (8 - s0 %% 8) %% 8         # rows start on an 8-byte boundary
    nr[i] <- max(0, min(m$mix_rc, m$n_rows - seen - sum(nr[seq_len(i - 1L)])))
  }
  rl <- m$row_len
  if (any(st + nr * rl > ps))
    stop("corrupt file: a page claims more rows than it can hold", call. = FALSE)
  pg <- which(nr > 0L)
  n_all <- sum(nr)

  # Deleted rows: pages flagged 0x0080 carry a bitmap after their rows, one
  # bit per row (first row = highest bit of the first byte).
  keep <- NULL
  del <- pg[bitwAnd(ty[pg], 0x0080L) != 0L]
  if (length(del)) {
    keep <- rep(TRUE, n_all)
    first <- c(0, cumsum(nr[pg]))            # rows before each page in pg
    for (i in del) {
      unused <- sb_int(P, pos[i] + (if (m$u64) 24 else 12), m$isz, e)
      bo <- st[i] + min(nr[i], m$n_rows) * rl + unused
      nb <- (nr[i] + 7) %/% 8
      if (bo + nb > ps)
        stop("corrupt file: deleted-row bitmap outside its page", call. = FALSE)
      bits <- P[pos[i] + bo + seq_len(nb)]
      flags <- matrix(as.logical(rawToBits(bits)), 8L)[8:1, , drop = FALSE]
      dropped <- which(flags[seq_len(nr[i])])
      keep[first[match(i, pg)] + dropped] <- FALSE
    }
  }

  v <- m$vars
  n <- .Call(C_sas7bdat_decode, P, as.double(ps), as.integer(pg - 1L),
             as.integer(st[pg]), as.integer(nr[pg]), keep, as.double(rl),
             as.integer(v$offset[sel]), as.integer(v$width[sel]),
             v$type[sel] == "double", identical(e, "big"),
             as.double(max_rows), out, as.double(out_start),
             as.integer(nthreads), lev, nlev, factor_levels, seen_text)
  list(n = n, n_all = n_all)
}

# Compressed files: find and decompress the rows on a batch of pages in C
# (see C_sas7bdat_inflate in src/sas7bdat.cpp), then decode them as if they
# were pages of rows_per_vpage rows each. Anything C_sas7bdat_inflate cannot
# decode with certainty comes back as list(unsupported = <reason>), and the
# file is then read with haven.
sb_batch_compressed <- function(P, m, sel, max_rows, out, out_start, nthreads,
                                lev, nlev, factor_levels, started, rows_per_vpage,
                                seen_text = vector("list", length(sel))) {
  z <- .Call(C_sas7bdat_inflate, P, as.double(m$page_size),
             as.integer(c(m$u64, m$endian == "big")), as.double(m$row_len),
             match(m$compression, c("RLE", "RDC")), as.double(max_rows),
             started, rows_per_vpage, as.integer(nthreads))
  if (z$status != 0L) return(list(unsupported = z$reason))
  n <- z$n
  if (n > 0) {
    nv <- ceiling(n / rows_per_vpage)
    cnt <- rep(rows_per_vpage, nv)
    cnt[nv] <- n - (nv - 1) * rows_per_vpage
    v <- m$vars
    k <- .Call(C_sas7bdat_decode, z$block,
               as.double(rows_per_vpage * m$row_len), as.integer(seq_len(nv) - 1L),
               integer(nv), as.integer(cnt), NULL, as.double(m$row_len),
               as.integer(v$offset[sel]), as.integer(v$width[sel]),
               v$type[sel] == "double", identical(m$endian, "big"),
               as.double(max_rows), out, as.double(out_start),
               as.integer(nthreads), lev, nlev, factor_levels, seen_text)
    if (k != n) stop("internal error: decoded ", k, " of ", n, " rows",
                     call. = FALSE)
  }
  list(n = n, n_all = n, n_found = z$n_found, started = z$started)
}

# TRUE if a page holds rows inside subheaders (compressed, moved or
# subheader-stored rows): a pointer with a compression code other than
# 0 (none) or 1 (truncated), or an uncompressed row-type subheader without
# a metadata signature.
sb_row_subheaders <- function(p, nsub, m) {
  known <- c(-134744073L, -151587082L, -1024L, -1026L, -8L, -4L, -3L, -2L, -1L)
  for (k in seq_len(nsub)) {
    ptr <- sb_pointer(p, k, m)
    if (ptr$len == 0 || ptr$comp == 1L) next
    if (ptr$comp != 0L) return(TRUE)
    if (ptr$type == 1L &&
        !sb_sig(p[ptr$off + seq_len(min(ptr$len, 8))], m) %in% known)
      return(TRUE)
  }
  FALSE
}

# ---- metadata -------------------------------------------------------------

sb_magic <- as.raw(c(0xc2, 0xea, 0x81, 0x60, 0xb3, 0x14, 0x11, 0xcf, 0xbd,
                     0x92, 0x08, 0x00, 0x09, 0xc7, 0x31, 0x8c, 0x18, 0x1f,
                     0x10, 0x11))

sb_corrupt <- function(...) stop("corrupt file: ", ..., call. = FALSE)

sb_meta <- function(file) {
  size <- file.size(file)
  con <- file(file, "rb")
  on.exit(close(con))
  h <- readBin(con, "raw", 1024L)
  if (length(h) < 1024L || !identical(h[13:32], sb_magic))
    stop("'", file, "' is not a SAS data file (sas7bdat)",
         if (identical(h[seq_len(min(20L, length(h)))], xpt_magic))
           "; use fread_xpt()", call. = FALSE)
  u64 <- h[33] == as.raw(0x33)
  a1 <- if (h[36] == as.raw(0x33)) 4 else 0
  if (!h[38] %in% as.raw(c(0, 1))) sb_corrupt("unknown byte order")
  e <- if (h[38] == as.raw(0x01)) "little" else "big"
  m <- list(endian = e, u64 = u64, isz = if (u64) 8 else 4,
            boff = if (u64) 32 else 16, ptr_size = if (u64) 24 else 12,
            # doubles, so page offsets cannot overflow in files over 2 GB
            hdr_len = as.numeric(sb_i32(h, 196 + a1, e)),
            page_size = as.numeric(sb_i32(h, 200 + a1, e)),
            encoding = sb_encoding(as.integer(h[71])))
  m$phdr <- m$boff + 8                     # page header; pointers start here
  if (is.na(m$hdr_len) || m$hdr_len < 1024 || m$hdr_len > size)
    sb_corrupt("invalid header length")
  if (is.na(m$page_size) || m$page_size < 1024 || m$page_size > 2^30)
    sb_corrupt("invalid page size")
  m$page_count <- floor((size - m$hdr_len) / m$page_size)
  if (m$page_count < 1) sb_corrupt("no pages")

  page <- function(i) {
    seek(con, m$hdr_len + i * m$page_size)
    p <- readBin(con, "raw", m$page_size)
    if (length(p) < m$page_size) sb_corrupt("short page")
    p
  }
  ptype <- function(p) sb_u16(p, m$boff, e)
  is_data <- function(t) bitwAnd(t, 0x0F00L) == 0x0100L

  # Metadata pages at the start of the file, up to the first data page ...
  subs <- list()
  first_data <- m$page_count
  for (i in seq_len(m$page_count) - 1) {
    p <- page(i)
    t <- ptype(p)
    if (is_data(t)) { first_data <- i; break }
    new <- sb_subheaders(p, t, m)
    subs <- c(subs, new)
    # A compressed file keeps its rows on metadata pages, so it has no data
    # page to stop at. Stop at the first page with compressed rows instead:
    # looking through all of them here would take very long.
    if (sb_has_rows(new)) { first_data <- i; break }
  }
  # ... and amended metadata pages at the end, after the last data page.
  tail_subs <- list()
  i <- m$page_count - 1
  while (i > first_data) {
    p <- page(i)
    t <- ptype(p)
    if (is_data(t)) break
    new <- sb_subheaders(p, t, m)
    if (sb_has_rows(new)) break
    tail_subs <- c(new, tail_subs)
    i <- i - 1
  }
  # Sometimes data pages follow the amended pages. If some variables are
  # still undescribed (each has one format-and-label subheader), look further
  # back, reading only page headers until the amended pages are found.
  if (!length(tail_subs) && i > first_data && sb_incomplete(subs, m)) {
    while (i > first_data) {
      seek(con, m$hdr_len + i * m$page_size)
      t <- ptype(readBin(con, "raw", m$phdr))
      if (is_data(t)) {
        if (length(tail_subs)) break
      } else if (!sb_skip_page(t)) {
        tail_subs <- c(sb_subheaders(page(i), t, m), tail_subs)
      }
      i <- i - 1
    }
  }
  subs <- c(subs, tail_subs)

  sig <- vapply(subs, function(x) x$sig, integer(1))
  isz <- m$isz
  texts <- lapply(subs[which(sig == -3L)], function(x) x$s[-seq_len(isz)])
  one <- function(s, min_len, what) {
    k <- which(sig == s)
    if (!length(k)) sb_corrupt("no ", what, " subheader")
    x <- subs[[k[1]]]$s
    if (length(x) < min_len) sb_corrupt(what, " subheader too short")
    x
  }
  rs <- one(-134744073L, 16 * isz, "row size")
  m$row_len <- sb_int(rs, 5 * isz, isz, e)
  m$n_rows  <- sb_int(rs, 6 * isz, isz, e)
  m$n_del   <- sb_int(rs, 7 * isz, isz, e)
  m$mix_rc  <- sb_int(rs, 15 * isz, isz, e)
  ncol <- sb_int(one(-151587082L, 2 * isz, "column size"), isz, isz, e)
  if (m$n_del > m$n_rows) m$n_del <- 0
  m$n_live <- m$n_rows - m$n_del

  txt <- function(s, o) {
    if (o + 6 > length(s)) return("")
    idx <- sb_u16(s, o, e); off <- sb_u16(s, o + 2, e); ln <- sb_u16(s, o + 4, e)
    if (ln == 0L || idx >= length(texts)) return("")
    blob <- texts[[idx + 1L]]
    if (off >= length(blob)) return("")
    sb_text(blob[off + seq_len(min(ln, length(blob) - off))], m$encoding)
  }

  # Compression: the method is named in the text that the row size
  # subheader points to, 118 bytes before its end (as ReadStat reads it);
  # pandas finds the same name in the first text subheader. Both must agree.
  # COMPRESS=CHAR is "SASYZCRL" (RLE), COMPRESS=BINARY is "SASYZCR2" (RDC).
  lit <- if (length(rs) >= (if (u64) 250 else 190)) txt(rs, length(rs) - 118) else ""
  in_text <- if (length(texts))
    c(RLE = length(grepRaw("SASYZCRL", texts[[1]])) > 0,
      RDC = length(grepRaw("SASYZCR2", texts[[1]])) > 0) else c(RLE = FALSE, RDC = FALSE)
  method <- switch(lit, SASYZCRL = "RLE", SASYZCR2 = "RDC", NULL)
  if (!is.null(method) && sum(in_text) == 1L && in_text[[method]]) {
    m$compression <- method
  } else if (nzchar(lit) || any(in_text) ||
             (length(texts) && length(grepRaw("SASYZCR", texts[[1]])))) {
    m$unsupported <- paste0("compressed in a way fread_sas() does not ",
                            "recognize (", if (nzchar(lit)) lit else "unnamed", ")")
  }
  if (anyNA(sig) && is.null(m$compression) && is.null(m$unsupported))
    m$unsupported <- "a file with compressed rows but no compression method"
  if (!is.null(m$compression) && m$n_del > 0)
    m$unsupported <- "a compressed file with deleted rows"
  if (!is.null(m$compression) && (m$row_len < 1 || m$row_len > 2^24))
    m$unsupported <- paste0("a compressed file with rows of ",
                            m$row_len, " bytes")

  # Row checks apply to uncompressed files with variables. (Compressed rows
  # are smaller, so a compressed file can hold more rows than this allows.)
  if (ncol > 0 && is.null(m$unsupported) && is.null(m$compression)) {
    if (m$row_len < 1 || m$row_len > m$page_size - m$phdr)
      sb_corrupt("invalid row length (", m$row_len, ")")
    capacity <- m$page_count * floor((m$page_size - m$phdr) / m$row_len)
    if (m$n_rows > capacity)
      sb_corrupt("the header claims ", m$n_rows, " rows, more than the file holds")
    if (ncol > m$row_len)
      sb_corrupt("invalid number of variables (", ncol, ")")
  }
  if (ncol > 0 && !is.null(m$compression)) {
    if (ncol > m$row_len)
      sb_corrupt("invalid number of variables (", ncol, ")")
    # Each compressed row takes at least a subheader pointer and one byte.
    capacity <- m$page_count * floor((m$page_size - m$phdr) / (m$ptr_size + 1))
    if (m$n_rows > capacity)
      sb_corrupt("the header claims ", m$n_rows, " rows, more than the file holds")
  }
  if (ncol > 1e6) sb_corrupt("invalid number of variables (", ncol, ")")
  nm <- character(0); off <- numeric(0); wd <- numeric(0); ty <- integer(0)
  fmt <- character(0); lab <- character(0)
  for (x in subs) {
    s <- x$s; len <- length(s)
    if (identical(x$sig, -1L)) {                       # column names
      cmax <- max(0, if (u64) (len - 28) %/% 8 else (len - 20) %/% 8)
      for (i in seq_len(cmax) - 1) nm <- c(nm, txt(s, isz + 8 + 8 * i))
    } else if (identical(x$sig, -4L)) {                # column attributes
      esz <- isz + 8
      cmax <- max(0, if (u64) (len - 28) %/% 16 else (len - 20) %/% 12)
      for (i in seq_len(cmax) - 1) {
        b <- isz + 8 + i * esz
        off <- c(off, sb_int(s, b, isz, e))
        wd  <- c(wd, sb_i32(s, b + isz, e))
        ty  <- c(ty, as.integer(s[b + isz + 7]))
      }
    } else if (identical(x$sig, -1026L)) {             # format and label
      fmt <- c(fmt, txt(s, if (u64) 46 else 34))
      lab <- c(lab, txt(s, if (u64) 52 else 40))
    }
  }
  if (length(nm) < ncol || length(off) < ncol)
    sb_corrupt("variable names or attributes missing")
  length(fmt) <- length(lab) <- ncol
  fmt[is.na(fmt)] <- ""
  lab[is.na(lab)] <- ""
  v <- data.frame(name = nm[seq_len(ncol)],
                  type = ifelse(ty[seq_len(ncol)] == 2L, "character", "double"),
                  offset = off[seq_len(ncol)],
                  width = as.integer(wd[seq_len(ncol)]),
                  format = fmt, label = lab, stringsAsFactors = FALSE)
  if (!all(ty[seq_len(ncol)] %in% 1:2)) sb_corrupt("unknown variable type")
  if (anyNA(v$width) || any(v$width < 1) || any(v$offset + v$width > m$row_len))
    sb_corrupt("a variable lies outside the row")
  if (any(v$type == "double" & v$width > 8))
    sb_corrupt("numeric variable wider than 8 bytes")
  if (anyDuplicated(v$name)) {
    v$name <- make.unique(v$name, sep = "_")
    warning("duplicate variable names in '", basename(file), "' made unique",
            call. = FALSE)
  }
  m$vars <- v
  m
}

# Subheader pointer k (1-based) on page p, with its bounds checked.
sb_pointer <- function(p, k, m) {
  e <- m$endian
  base <- m$phdr + (k - 1) * m$ptr_size
  if (base + m$ptr_size > length(p)) sb_corrupt("subheader pointer outside page")
  ptr <- list(off = sb_int(p, base, m$isz, e),
              len = sb_int(p, base + m$isz, m$isz, e),
              comp = as.integer(p[base + 2 * m$isz + 1]),
              type = as.integer(p[base + 2 * m$isz + 2]))
  # Truncated and other special entries (comp not 0) are never followed, and
  # their positions need not be valid.
  if (ptr$comp == 0L && ptr$len > 0 && (ptr$off < m$phdr || ptr$off + ptr$len > length(p)))
    sb_corrupt("subheader outside page")
  ptr
}

# TRUE for pages that hold neither rows nor metadata and must be skipped:
# index pages (0x8000) and pages of compressed data's bookkeeping (0x9000).
# As in ReadStat, either of the bits in 0x9000 marks such a page, unless it is
# a data page.
sb_skip_page <- function(t)
  bitwAnd(t, 0x9000L) != 0L & bitwAnd(t, 0x0F00L) != 0x0100L

# TRUE if any of these subheaders is a compressed row (see sb_subheaders()).
sb_has_rows <- function(subs)
  anyNA(vapply(subs, function(x) x$sig, integer(1)))

# TRUE if there are fewer format-and-label subheaders than variables.
sb_incomplete <- function(subs, m) {
  sig <- vapply(subs, function(x) x$sig, integer(1))
  k <- which(sig == -151587082L)
  if (!length(k)) return(TRUE)
  s <- subs[[k[1]]]$s
  length(s) >= 2 * m$isz && sum(sig == -1026L, na.rm = TRUE) <
    sb_int(s, m$isz, m$isz, m$endian)
}

# Subheaders on a metadata or mix page: a list of list(sig, s); sig is NA for
# compressed data.
sb_subheaders <- function(p, t, m) {
  if (sb_skip_page(t) || !bitwAnd(t, 0x0F00L) %in% c(0L, 0x0200L, 0x0400L))
    return(list())
  nsub <- sb_u16(p, m$boff + 4, m$endian)
  if (m$phdr + nsub * m$ptr_size > length(p))
    sb_corrupt("too many subheaders on a page")
  out <- vector("list", nsub)
  for (k in seq_len(nsub)) {
    ptr <- sb_pointer(p, k, m)
    if (ptr$len == 0 || ptr$comp == 1L) next
    if (ptr$comp != 0L) {
      out[[k]] <- list(sig = NA_integer_, s = raw(0))
      next
    }
    s <- p[ptr$off + seq_len(ptr$len)]
    if (length(s) < 4L) next
    out[[k]] <- list(sig = sb_sig(s, m), s = s)
  }
  out[!vapply(out, is.null, NA)]
}

# ---- small helpers --------------------------------------------------------

# Subheader signature: the first 4 bytes; on big-endian 64-bit files bytes
# 5 to 8 when the first four are FF FF FF FF (as ReadStat reads it).
sb_sig <- function(s, m) {
  sig <- sb_i32(s, 0, m$endian)
  if (m$u64 && m$endian == "big" && identical(sig, -1L) && length(s) >= 8L)
    sig <- sb_i32(s, 4, m$endian)
  sig
}

# Integers at 0-based offset o of raw vector b. Bytes beyond the end of b
# are an error (b[...] would silently give 00 bytes).
sb_bytes <- function(b, o, n) {
  if (o < 0 || o + n > length(b)) sb_corrupt("read past the end of a block")
  b[o + seq_len(n)]
}
sb_i32 <- function(b, o, e)
  readBin(sb_bytes(b, o, 4), "integer", size = 4L, endian = e)
sb_u16 <- function(b, o, e)
  readBin(sb_bytes(b, o, 2), "integer", size = 2L, signed = FALSE, endian = e)
# A 4- or 8-byte unsigned integer, as a double. Built from the bytes so it
# can never be NA or overflow (R integers stop at 2^31 - 1), whatever the file
# holds; nonsense values are then caught by the range checks.
sb_int <- function(b, o, size, e) {
  x <- as.numeric(sb_bytes(b, o, size))
  if (e == "big") x <- rev(x)
  sum(x * 256^(seq_len(size) - 1))
}

# Text from a raw block: NULs become blanks, trailing blanks are dropped,
# and non-ASCII text is converted from the file's encoding to UTF-8.
sb_text <- function(b, enc) {
  if (!length(b)) return("")
  b[b == as.raw(0L)] <- as.raw(32L)
  # (as bytes: text that is not UTF-8 would be an error in a UTF-8 session)
  x <- sub(" +$", "", rawToChar(b), useBytes = TRUE)
  if (any(b > as.raw(127L))) x <- iconv(x, enc, "UTF-8", sub = "?")
  if (is.na(x)) "" else x
}

# Encoding code in byte 71 of the header (codes as in ReadStat). Code 0 and
# unknown codes mean SAS's default, Windows-1252.
sb_encoding <- function(code) {
  tab <- c(`20` = "UTF-8", `28` = "US-ASCII", `29` = "ISO-8859-1",
           `30` = "ISO-8859-2", `31` = "ISO-8859-3", `32` = "ISO-8859-4",
           `33` = "ISO-8859-5", `34` = "ISO-8859-6", `35` = "ISO-8859-7",
           `36` = "ISO-8859-8", `37` = "ISO-8859-9", `40` = "ISO-8859-15",
           `41` = "CP437", `42` = "CP850", `43` = "CP852",
           `60` = "WINDOWS-1250", `61` = "WINDOWS-1251", `62` = "WINDOWS-1252",
           `63` = "WINDOWS-1253", `64` = "WINDOWS-1254", `65` = "WINDOWS-1255",
           `66` = "WINDOWS-1256", `67` = "WINDOWS-1257", `68` = "WINDOWS-1258",
           `69` = "MACROMAN", `118` = "CP950", `123` = "BIG5",
           `125` = "GB18030", `126` = "CP936", `134` = "EUC-JP",
           `136` = "CP932", `138` = "CP932", `140` = "EUC-KR",
           `141` = "CP949", `142` = "CP949", `205` = "GB18030",
           `227` = "ISO-8859-14", `242` = "ISO-8859-13")
  x <- tab[as.character(code)]
  if (is.na(x)) "WINDOWS-1252" else unname(x)
}

# SAS date, datetime and time formats, by haven's rules (src/datetime.cpp in
# haven 2.6.0). SAS counts days and seconds from 1960-01-01.
sb_as_date <- function(x, format) {
  f <- toupper(sub("[0-9.]+$", "", format))
  if (!nzchar(f)) return(x)
  pre <- function(p) any(startsWith(f, p))
  datetime <- c("DATETIME", "DT", "DATEAMPM", "MDYAMPM", "NLDATMT", "NLDATM",
                "IS8601DN", "IS8601DT", "IS8601DZ", "B8601DN", "B8601DT",
                "B8601DX", "B8601DZ", "B8601LX", "E8601DN", "E8601DT",
                "E8601DX", "E8601DZ", "E8601LX")
  date <- c("DATE", "NLDATE", "DOWNAME", "IS8601DA", "B8601DA", "E8601DA",
            "MMDDYY", "DDMMYY", "YYMMDD", "MMYY", "YYMM", "YY", "WORDDAT",
            "NENGO", "JULIAN", "JULDAY", "PDJULG", "PDJULI")
  date_exact <- c("DAY", "WEEKDATE", "WEEKDATX", "WEEKDAY", "WEEKU", "WEEKV",
                  "WEEKW", "MONNAME", "MONTH", "MONYY", "MON", "QTR", "QTRR",
                  "YEAR")
  time <- c("TIME", "TIMEAMPM", "NLTIM", "TOD", "HOUR", "HHMM", "MMSS",
            "IS8601T", "B8601T", "B8601LZ", "E8601T", "E8601LZ")
  if (pre(datetime))
    return(structure(sb_sas_leap(x, 86400) - 315619200, class = c("POSIXct", "POSIXt"),
                     tzone = "UTC"))
  if (pre(date) || f %in% date_exact)
    return(structure(sb_sas_leap(x, 1) - 3653, class = "Date"))
  if (pre(time))
    return(structure(x, units = "secs", class = c("hms", "difftime")))
  x
}

sb_fallback <- function(file, cols, n_max, why, fallback, factor_levels = 0L,
                        dates = TRUE, labels = TRUE) {
  if (!fallback || !requireNamespace("haven", quietly = TRUE))
    stop("'", basename(file), "' is ", why, ", which fread_sas() does ",
         "not decode; read it with haven::read_sas()", call. = FALSE)
  message("fread_sas(): ", basename(file), " is ", why,
          "; reading it with haven::read_sas()")
  x <- haven::read_sas(file, n_max = n_max)
  # `cols` holds SAS names here (already checked against the file)
  if (!is.null(cols)) x <- x[cols]
  x <- as.data.table(x)
  setnames(x, sb_r_names(names(x)))
  # haven always converts dates and keeps labels; undo that if not wanted. Before
  # version 2.6.0 it did not correct dates after February 4000 (see sb_sas_leap()).
  leap <- utils::packageVersion("haven") >= "2.6.0"
  for (j in seq_along(x)) {
    z <- x[[j]]
    if (!dates && inherits(z, c("Date", "POSIXct", "difftime"))) {
      set(x, j = j, value = sb_undate(z, leap))
    } else if (!leap && inherits(z, c("Date", "POSIXct"))) {
      y <- as.vector(sb_undate(z, FALSE))
      set(x, j = j, value = z + (sb_sas_leap(y, if (inherits(z, "Date")) 1 else 86400) - y))
    }
    if (!labels) setattr(x[[j]], "label", NULL)
  }
  # The same factor rule as for files decoded here
  if (factor_levels > 0L && nrow(x) > 0L)
    for (j in which(vapply(x, is.character, NA)))
      if (uniqueN(x[[j]]) <= factor_levels) {
        s <- as.vector(x[[j]])
        f <- factor(s, levels = sort(unique(s), method = "radix"))
        attr(f, "label") <- attr(x[[j]], "label")
        set(x, j = j, value = f)
      }
  x
}

# The number SAS stores for a date, datetime or time: the reverse of
# sb_as_date(). Keeps the variable label. `leap`: does x have the correction made
# by sb_sas_leap()?
sb_undate <- function(x, leap = TRUE) {
  day <- if (inherits(x, "Date")) 1 else if (inherits(x, "POSIXct")) 86400 else 0
  y <- as.vector(unclass(x)) + 3653 * day
  if (leap && day > 0) y <- y - day * ((y >= 745155 * day) + (y >= 2206125 * day))
  attr(y, "label") <- attr(x, "label")
  y
}
