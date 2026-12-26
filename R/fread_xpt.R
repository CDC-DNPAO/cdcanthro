# fread_xpt(): fast read of a SAS transport file (.xpt), modeled on
# fread_sas(). NHANES data, for example, are distributed in this format.
# sas_vars() (R/fread_sas7bdat.R) also lists the variables of these files.
#
# SAS publishes the format. A file is a series of 80-byte records:
#   LIBRARY header, 2 records (SAS version, dates)
#   MEMBER and DSCRPTR headers, 2 records (dataset name and label, dates)
#   NAMESTR header with the number of variables, then 140 bytes per variable
#     (type, width, name, label, format), padded with blanks to 80
#   OBS header, then the rows, one after another, padded with blanks to 80
# Version 8 files (names up to 32 characters, text over 200) have headers with
# slightly different names, and may have a LABELV8 or LABELV9 section with
# long labels before the OBS header.
#
# How the work is split: R reads the headers, checks them, and works out how
# many rows there are; the rows are read in batches and decoded by the same
# C++ code as fread_sas() (C_sas7bdat_decode in src/sas7bdat.cpp), which is
# told that numbers are in IBM format (ibm_number() there). The factor, text,
# date and variable name rules are therefore those of fread_sas().
#
# Number of rows: version 8 files can state it, others do not, so it follows
# from the size of the file, and two things need care (see xpt_rows()):
#   - Padding. If rows are shorter than 80 bytes, the blanks at the end can
#     look like more rows, all blank. Blank rows at the end are dropped if the
#     data have a numeric variable (blanks are never a number SAS writes).
#     If all variables are character, a blank row could be real: rows are then
#     dropped only as far as padding (under 80 bytes) can explain them.
#   - More datasets. A file can hold several, with nothing to say so before
#     the second one's headers. The rows are searched for these as they are
#     read; only the first dataset is returned, with a warning.
#
# Not read: files made with PROC CPORT, which have the same extension but an
# unpublished format. haven does not read them either.
#
# Corrupt files: as in fread_sas(), every count and length taken from the file
# is checked before use, and one that does not fit gives an error starting
# "corrupt file:". But a file cut short exactly between two rows cannot be
# recognized, unless it states its number of rows.
#
# Zip files: each .xpt file in a .zip file is unzipped to a temporary file, which
# is deleted after it is read; see xpt_zip(). If there are several, `member`
# says which one to read, or "all" for a list of them all.
#
# Blanks at the end of a file name: CDC's BRFSS files are called, for example,
# "LLCP2025.XPT ". With trailing = TRUE these are found without the blank, on
# disk (xpt_find()) and in a zip file (xpt_zip()).
#
# Differences from haven::read_xpt():
#   - special missing values (.A to .Z, ._) become NA, not tagged NAs;
#   - the result is a data.table, and text can be returned as factors;
#   - text that is not valid UTF-8 is converted from Windows-1252.

fread_xpt <- function(file, cols = NULL, n_max = Inf, dates = TRUE,
                      labels = TRUE, batch_mb = 64,
                      nthreads = data.table::getDTthreads(),
                      factor_levels = 10, member = NULL, trailing = TRUE) {
  file <- xpt_find(file, trailing)
  sb_check_args(file, cols, n_max, dates, labels, batch_mb, TRUE, nthreads,
                factor_levels)
  xpt_check_member(file, member)
  read <- function(path, label)
    xpt_fread(path, label, cols, n_max, dates, labels, batch_mb, nthreads,
              factor_levels)
  if (xpt_is_zip(file)) xpt_zip(file, member, trailing, read) else read(file, file)
}

# Read one transport file. `file` is the name to use in messages.
xpt_fread <- function(path, file, cols, n_max, dates, labels, batch_mb, nthreads,
                      factor_levels) {
  m <- xpt_meta(path, file)
  sel <- sb_match_cols(cols, m$vars$name)
  if (!length(sel)) return(data.table())
  r <- xpt_read(path, m, sel, n_max, batch_mb * 2^20, as.integer(nthreads),
                as.integer(factor_levels))
  if (r$more)
    warning("'", basename(file), "' holds more than one dataset; only the ",
            "first", if (nzchar(m$dataset)) paste0(" (", m$dataset, ")"),
            " was read", call. = FALSE)
  sb_result(r$cols, m$vars, sel, dates, labels)
}

# sas_vars() for a transport file
xpt_vars <- function(path, file = path) {
  m <- xpt_meta(path, file)
  v <- m$vars[, c("name", "type", "width", "format", "label")]
  rd <- sb_reader(path)
  on.exit(rd$close())
  n <- xpt_rows(rd, m, m$size)
  # Look for a second dataset, 80 MB at a time
  at <- m$start
  while (is.null(m$n_rows) && at < n$end) {
    len <- min(80 * 2^20, n$end - at)
    end <- xpt_next(rd$read(at, min(len + 160, m$size - at)), at, len)
    if (!is.null(end)) {
      n <- xpt_rows(rd, m, end)
      break
    }
    at <- at + len
  }
  attr(v, "rows") <- n$n
  attr(v, "encoding") <- "unknown"
  attr(v, "compression") <- "none"
  v
}

# ---- finding the file ---------------------------------------------------

# If there is no file called `file`, look for one whose name differs only in
# blanks at the end (up to 10). Returns the name to use. If there is no such
# file either, `file` is returned, and sb_check_args() gives the error.
xpt_find <- function(file, trailing) {
  if (!is.logical(trailing) || length(trailing) != 1L || is.na(trailing))
    stop("'trailing' must be TRUE or FALSE", call. = FALSE)
  if (!is.character(file) || length(file) != 1L || is.na(file) || file.exists(file))
    return(file)
  base <- sub(" +$", "", file)
  if (!nzchar(base) || grepl("[/\\]$", base)) return(file)
  x <- paste0(base, strrep(" ", 0:10))
  x <- x[file.exists(x) & !dir.exists(x)]
  if (!length(x)) return(file)
  if (!trailing)
    stop("file not found: '", file, "'. There is a file '", x[1], "', whose name ",
         "differs in blanks at the end; to read it, use trailing = TRUE",
         call. = FALSE)
  if (length(x) > 1L)
    stop("file not found: '", file, "'. There are ", length(x), " files whose ",
         "names differ from this only in blanks at the end", call. = FALSE)
  x
}

# ---- zip files ----------------------------------------------------------

# Recognized by the first bytes, not by the name
xpt_is_zip <- function(file)
  identical(readBin(file, "raw", 4L), as.raw(c(0x50, 0x4b, 0x03, 0x04)))

xpt_check_member <- function(file, member) {
  if (is.null(member)) return(invisible())
  if (!is.character(member) || length(member) != 1L || is.na(member) || !nzchar(member))
    stop("'member' must be NULL, \"all\", or the name of one file in the zip file",
         call. = FALSE)
  if (member != "all" && !xpt_is_zip(file))
    stop("'member' is for zip files, and '", file, "' is not one", call. = FALSE)
}

# Read from a zip file. read(path, label) is applied to the .xpt file wanted, or
# to each one for member = "all"; `path` is a temporary file, deleted before the
# next one is unzipped, and `label` is the name to use in messages. Returns the
# result, or for "all" a list of results, named after the files. If there is only
# one .xpt file, `member` is not needed and "all" gives its result, not a list.
# Other files are ignored, as are the "__MACOSX/._name" files that macOS adds.
# If `trailing`, names may have blanks at the end, which are dropped from the
# names shown and returned.
xpt_zip <- function(file, member, trailing, read) {
  l <- tryCatch(suppressWarnings(utils::unzip(file, list = TRUE)),
                error = function(e) xpt_zip_bad(file, "it is damaged or incomplete"))
  l$crc <- xpt_zip_crc(file, nrow(l))
  blank <- grepl("[.]xpt +$", l$Name, ignore.case = TRUE, useBytes = TRUE)
  x <- l[grepl(if (trailing) "[.]xpt *$" else "[.]xpt$", l$Name, ignore.case = TRUE, useBytes = TRUE) &
           !grepl("(^|[/\\])[.]_[^/\\]*$", l$Name, useBytes = TRUE), ]
  if (!nrow(x))
    xpt_zip_bad(file, "it holds no .xpt file (", xpt_zip_list(xpt_zip_show(l$Name)), ")",
                if (any(blank)) paste0(". The name of one ends in a blank; to read it, ",
                                       "use trailing = TRUE"))
  show <- xpt_zip_show(x$Name)
  if (anyDuplicated(x$Name))
    xpt_zip_bad(file, "it holds two files named ", show[anyDuplicated(x$Name)])

  one <- function(k) {
    label <- if (nrow(x) == 1L) file else file.path(file, show[k])
    path <- xpt_unzip(file, x$Name[k], x$Length[k], x$crc[k], label)
    on.exit(unlink(path))
    read(path, label)
  }
  if (!is.null(member) && member != "all") {
    k <- xpt_zip_match(file, member, show)
    return(one(k))
  }
  if (nrow(x) == 1L) return(one(1L))
  if (is.null(member))
    stop("'", file, "' holds ", nrow(x), " .xpt files: ", xpt_zip_list(show),
         ". Use the 'member' argument to choose one, or member = \"all\" to get ",
         "a list of them all", call. = FALSE)
  # All: say in an error which file it is about
  res <- lapply(seq_len(nrow(x)), function(k)
    tryCatch(one(k), error = function(e) {
      m <- conditionMessage(e)
      stop(if (!grepl(show[k], m, fixed = TRUE)) paste0("in '", show[k], "': "), m,
           call. = FALSE)
    }))
  # Named without folder and extension, or with the folder if that is needed to
  # tell two files apart
  nm <- sub("[.][^.]*$", "", show)
  short <- sub("^.*[/\\]", "", nm)
  names(res) <- if (anyDuplicated(short)) make.unique(nm) else short
  res
}

# Position in `names` of the file that `member` means: the full name in the zip
# file, or without the folder, or also without ".xpt". The first of these that
# fits is used, with upper and lower case as given if possible.
xpt_zip_match <- function(file, member, names) {
  base <- sub("^.*[/\\]", "", names)
  member <- sub(" +$", "", member)
  for (nm in list(names, base, sub("[.][^.]*$", "", base))) {
    for (same in list(identity, tolower)) {
      k <- which(same(nm) == same(member))
      if (length(k) == 1L) return(k)
      if (length(k))
        stop("member = \"", member, "\" fits more than one file in '", file, "': ",
             xpt_zip_list(names[k]), "; give the full name", call. = FALSE)
    }
  }
  stop("member = \"", member, "\" is not in '", file, "', which holds: ",
       xpt_zip_list(names), call. = FALSE)
}

xpt_zip_list <- function(names)
  paste(c(utils::head(names, 20L), if (length(names) > 20L) "..."), collapse = ", ")

xpt_zip_bad <- function(file, ...)
  stop("cannot unzip '", file, "': ", ..., call. = FALSE)

# File names in a zip file as valid text; damaged ones may not be
xpt_zip_show <- function(x) {
  no <- !validEnc(x)
  x[no] <- iconv(x[no], "", "ASCII", sub = "?")
  sub(" +$", "", x)
}

# Unzip the file `name` in a zip file to a temporary file, and return the path
# of that. The caller deletes it.
#
# R's unzip() and unz() do not report a wrong checksum (CRC-32): damaged data
# can be unzipped without an error or warning, but with wrong values. So the
# size and checksum are compared here with those stated in the zip file. This
# also catches zip files over 4 GB that some programs write incorrectly.
xpt_unzip <- function(file, name, length, crc, label) {
  out <- tempfile("xpt_", fileext = ".xpt")
  ok <- FALSE
  on.exit(if (!ok) unlink(out))
  copy <- function() {                       # returns the size and checksum
    from <- unz(file, name, "rb")
    on.exit(close(from))
    to <- file(out, "wb")
    on.exit(close(to), add = TRUE)
    size <- 0
    sum <- 0
    while (length(b <- readBin(from, "raw", 2^23))) {
      writeBin(b, to)
      size <- size + length(b)
      sum <- .Call(C_xpt_crc32, b, sum)
    }
    c(size, sum)
  }
  x <- tryCatch(suppressWarnings(copy()), error = function(e) xpt_zip_bad(label,
    "it is damaged, protected by a password, or compressed in a way that R ",
    "cannot read"))
  if (x[1] != length || x[2] != crc)
    xpt_zip_bad(label, "the data in it are damaged (wrong size or checksum)")
  if (file.size(out) != x[1])
    xpt_zip_bad(label, "there is not enough space for it in the temporary folder (",
                tempdir(), ")")
  ok <- TRUE
  out
}

# The checksums stated in a zip file, in the order of unzip(list = TRUE). They
# are in the directory at the end of the file: one entry of 46 bytes, plus the
# name and two more texts, per file. An "end" record of 22 bytes, plus a
# comment, follows, and says how long the directory is. It is an error if the
# directory is not valid, or does not have n files. No checksum covers the file
# names, but each is stated twice, in the directory and before the file's data;
# it is also an error if these differ, as a file could then be missed.
xpt_zip_crc <- function(file, n) {
  invalid <- function() xpt_zip_bad(file, "its list of files is damaged")
  size <- file.size(file)
  con <- file(file, "rb")
  on.exit(close(con))
  get <- function(at, k) {
    seek(con, at)
    readBin(con, "raw", k)
  }
  num <- function(b, at, k) sum(as.integer(b[at + seq_len(k)]) * 256^(seq_len(k) - 1))

  k <- min(size, 65535 + 22 + 20)
  b <- get(size - k, k)
  end <- grepRaw(as.raw(c(0x50, 0x4b, 0x05, 0x06)), b, fixed = TRUE, all = TRUE)
  end <- end[end + 21 <= k]
  if (!length(end)) invalid()
  end <- end[length(end)] - 1                          # 0-based, in b
  len <- num(b, end + 12, 4)
  at <- size - k + end - len
  # Zip files over 4 GB have two more records (56 + 20 bytes) before the end
  if (end >= 20 && identical(b[end - 20 + 1:4], as.raw(c(0x50, 0x4b, 0x06, 0x07))))
    at <- at - 76
  if (at < 0) invalid()
  # Where the directory says files start is relative to this
  stated <- num(b, end + 16, 4)
  shift <- if (stated == 2^32 - 1) 0 else at - stated
  d <- get(at, len)
  crc <- numeric(0)
  p <- 0
  while (p + 46 <= length(d)) {
    if (!identical(d[p + 1:4], as.raw(c(0x50, 0x4b, 0x01, 0x02)))) invalid()
    crc <- c(crc, num(d, p + 16, 4))
    len <- num(d, p + 28, 2)
    start <- num(d, p + 42, 4)
    if (start < 2^32 - 1) {                            # not over 4 GB
      start <- start + shift
      if (start < 0 || start > size || p + 46 + len > length(d) ||
          !identical(get(start + 30, len), d[p + 46 + seq_len(len)])) invalid()
    }
    p <- p + 46 + len + num(d, p + 30, 2) + num(d, p + 32, 2)
  }
  if (length(crc) != n) invalid()
  crc
}

# ---- rows ---------------------------------------------------------------

xpt_magic <- charToRaw("HEADER RECORD*******")

xpt_is <- function(file)
  identical(readBin(file, "raw", 20L), xpt_magic)

# Read and decode the selected variables of the first n_max rows. Returns
# list(cols, more), more = TRUE if another dataset follows.
xpt_read <- function(file, m, sel, n_max, batch_bytes, nthreads, factor_levels) {
  v <- m$vars
  rl <- m$row_len
  rd <- sb_reader(file)
  on.exit(rd$close())
  # The decoder works on "pages": here, blocks of whole rows of about 1 MB,
  # so that threads can share the work. A batch is a number of these.
  per_page <- max(1, floor(2^20 / rl))
  per_batch <- per_page * max(1, floor(batch_bytes / (per_page * rl)))
  end <- m$size
  more <- FALSE
  repeat {
    nr <- xpt_rows(rd, m, end)
    more <- more || nr$end < m$size
    N <- min(nr$n, n_max)
    b <- sb_buffers(v, sel, N, factor_levels)
    filled <- 0
    again <- FALSE
    while (filled < N) {
      n <- min(per_batch, N - filled)
      at <- m$start + filled * rl
      P <- rd$read(at, min(n * rl + 160, m$size - at), nthreads)
      if (is.null(m$n_rows)) {
        stop_at <- xpt_next(P, at, n * rl)
        if (!is.null(stop_at)) {             # another dataset starts here:
          end <- stop_at                     # start again, up to that point
          more <- again <- TRUE
          break
        }
      }
      np <- ceiling(n / per_page)
      cnt <- rep(per_page, np)
      cnt[np] <- n - (np - 1) * per_page
      done <- .Call(C_sas7bdat_decode, P, as.double(per_page * rl),
                    seq_len(np) - 1L, integer(np), as.integer(cnt), NULL,
                    as.double(rl), as.integer(v$offset[sel]),
                    as.integer(v$width[sel]), v$type[sel] == "double", 2L,
                    Inf, b$out, as.double(filled), nthreads, b$lev, b$nlev,
                    b$factor_levels, b$seen_text)
      filled <- filled + done
    }
    if (!again) break
  }
  cols <- if (N == 0) b$out else
    sb_finish(b$out, v, sel, b$factor_levels, b$lev, b$nlev, b$seen_text,
              "unknown", nthreads)
  list(cols = cols, more = more)
}

# Does another dataset start in the first `len` bytes of P, which holds the
# file's bytes from position `at`? Its position in the file, or NULL. Records
# start at multiples of 80 bytes.
xpt_next <- function(P, at, len) {
  i <- .Call(C_xpt_member, P, as.double((80 - at %% 80) %% 80), as.double(len))
  if (i < 0) NULL else at + i
}

# Number of rows in the bytes from m$start up to `end`; see "Number of rows"
# at the top. Returns list(n, end), `end` being smaller than what was given if
# another dataset was found to start after the last whole row.
xpt_rows <- function(rd, m, end) {
  rl <- m$row_len
  size <- end - m$start
  if (rl == 0) return(list(n = 0, end = end))
  if (!is.null(m$n_rows)) {
    if (m$n_rows * rl > size)
      sb_corrupt("the header claims ", m$n_rows, " rows, more than the file holds")
    # A dataset after this one starts at the next record
    last <- m$start + m$n_rows * rl
    last <- last + (80 - last %% 80) %% 80
    rest <- if (last + 160 <= end) xpt_next(rd$read(last, 160), last, 80)
    return(list(n = m$n_rows, end = if (is.null(rest)) end else rest))
  }
  n <- floor(size / rl)
  # Bytes left over after the last whole row must be padding
  left <- size - n * rl
  if (left > 0) {
    at <- m$start + n * rl
    b <- rd$read(at, min(left + 160, m$size - at))
    if (!all(b[seq_len(left)] %in% as.raw(c(0x20, 0x00)))) {
      nxt <- xpt_next(b, at, left)
      if (is.null(nxt)) sb_corrupt("it ends in the middle of a row")
      return(xpt_rows(rd, m, nxt))
    }
  }
  # Blank rows at the end: `used` is the number of bytes up to the last one
  # that is not blank.
  floor_n <- if (all(m$vars$type == "character")) floor((size - 80) / rl) + 1 else 0
  floor_n <- max(0, floor_n)
  used <- n * rl
  while (used > floor_n * rl) {
    k <- min(2^20, used - floor_n * rl)
    i <- which(rd$read(m$start + used - k, k) != as.raw(0x20))
    if (length(i)) {
      used <- used - k + i[length(i)]
      break
    }
    used <- used - k
  }
  list(n = min(n, max(floor_n, ceiling(used / rl))), end = end)
}

# ---- headers ------------------------------------------------------------

# Read and check everything before the rows. Returns a list with the variables
# (vars), the bytes per row (row_len), the 0-based position of the first row
# (start), the size of the file, the dataset's name and, if the file states it,
# the number of rows (n_rows). `file` is the name to use in messages: that of
# the zip file, if `path` was unzipped from one.
xpt_meta <- function(path, file = path) {
  size <- file.size(path)
  rd <- sb_reader(path)
  on.exit(rd$close())
  pos <- 0
  get <- function(n) {                       # the next n bytes
    if (pos + n > size) sb_corrupt("it ends inside the headers")
    b <- rd$read(pos, n)
    pos <<- pos + n
    b
  }
  # The next record, which must be one of the headers `name`: returns the name
  # and the 32 bytes after "HEADER RECORD!!!!!!!" (counts).
  header <- function(name) {
    r <- get(80)
    is <- vapply(name, function(x)
      identical(r[1:48], charToRaw(sprintf("HEADER RECORD*******%-8sHEADER RECORD!!!!!!!", x))),
      NA)
    if (!any(is))
      sb_corrupt("the ", paste(name, collapse = " or "), " header is missing")
    list(name = name[is], rest = r[49:80])
  }
  # Digits i to j of a header's counts, as a number (blank or invalid: NA)
  count <- function(h, i, j) {
    x <- h$rest[i:j]
    x[x == as.raw(0L)] <- as.raw(0x20)
    x <- gsub("^ +| +$", "", rawToChar(x), useBytes = TRUE)
    if (grepl("^[0-9]+$", x, useBytes = TRUE)) as.numeric(x) else NA_real_
  }

  b <- if (size >= 80) rd$read(0, 80) else raw(80)
  if (!identical(b[1:20], xpt_magic)) {
    if (length(grepRaw("**COMPRESSED**", b, fixed = TRUE)))
      stop("'", file, "' was made with PROC CPORT, not in the transport ",
           "format that fread_xpt() reads; it can be read only in SAS ",
           "(PROC CIMPORT)", call. = FALSE)
    stop("'", file, "' is not a SAS transport file (xpt)",
         if (identical(b[13:32], sb_magic)) "; use fread_sas()", call. = FALSE)
  }
  v8 <- header(c("LIBRARY", "LIBV8"))$name == "LIBV8"
  get(160)                                   # SAS version and dates
  h <- header(if (v8) "MEMBV8" else "MEMBER")
  nsize <- count(h, 27, 30)                  # bytes per variable: 140, or 136 (VMS)
  if (is.na(nsize) || nsize == 0) nsize <- 140
  if (!nsize %in% c(136, 140) || (v8 && nsize != 140))
    sb_corrupt("invalid size of the variable descriptions (", nsize, ")")
  header(if (v8) "DSCPTV8" else "DSCRPTR")
  b <- get(160)                              # dataset name and label, dates
  m <- list(size = size, dataset = sb_text(b[9:(if (v8) 40 else 16)], "WINDOWS-1252"))
  nvar <- count(header(if (v8) "NAMSTV8" else "NAMESTR"), 5, 10)
  if (is.na(nvar) || pos + nvar * nsize > size)
    sb_corrupt("invalid number of variables")

  # One column of `ns` for each variable's description
  ns <- matrix(get(nvar * nsize), nsize, nvar)
  skip_pad <- function() pos <<- min(size, pos + (80 - pos %% 80) %% 80)
  skip_pad()
  u16 <- function(o) 256 * as.integer(ns[o + 1, ]) + as.integer(ns[o + 2, ])
  txt <- function(o, n) vapply(seq_len(nvar), function(j) xpt_text(ns[o + seq_len(n), j]), "")
  type <- u16(0)
  width <- u16(4)
  v <- data.frame(name = if (v8) txt(88, 32) else txt(8, 8),
                  type = ifelse(type == 2, "character", "double"),
                  offset = numeric(nvar), width = as.integer(width),
                  format = txt(56, 8), label = txt(16, 40),
                  stringsAsFactors = FALSE)
  npos <- 65536 * u16(84) + u16(86)

  h <- header(if (v8) c("OBSV8", "LABELV8", "LABELV9") else "OBS")
  if (h$name %in% c("LABELV8", "LABELV9")) {
    # Long names and labels (LABELV9: formats and informats too): the
    # variable's number, the length of each text, then the texts.
    k <- if (h$name == "LABELV8") 2 else 4
    nlab <- count(h, 1, 5)
    if (is.na(nlab) || nlab > nvar) sb_corrupt("invalid number of labels")
    for (i in seq_len(nlab)) {
      x <- as.integer(get(2 * (k + 1)))
      x <- 256 * x[c(TRUE, FALSE)] + x[c(FALSE, TRUE)]
      if (x[1] < 1 || x[1] > nvar) sb_corrupt("a label for a variable that does not exist")
      s <- vapply(x[-1], function(n) if (n > 0) xpt_text(get(n)) else "", "")
      if (nzchar(s[1])) v$name[x[1]] <- s[1]
      v$label[x[1]] <- s[2]
      if (k == 4 && nzchar(s[3])) v$format[x[1]] <- s[3]
    }
    skip_pad()
    h <- header("OBSV8")
  }
  if (v8) {
    n <- count(h, 1, 15)                     # 0 or blank: not stated
    if (!is.na(n) && n > 0) m$n_rows <- n
  }
  m$start <- pos

  if (!all(type %in% 1:2)) sb_corrupt("unknown variable type")
  if (any(width < 1)) sb_corrupt("a variable has no width")
  if (any(type == 1 & (width < 2 | width > 8)))
    sb_corrupt("a numeric variable is not 2 to 8 bytes wide")
  if (!all(nzchar(v$name))) sb_corrupt("a variable has no name")
  m$row_len <- sum(width)
  if (m$row_len > 2^30) sb_corrupt("invalid row length (", m$row_len, ")")
  # Each variable's place in the row. Readers take the variables to follow one
  # another in the order listed; the position is also stated (npos). Use it
  # if it differs, but fills the row exactly.
  v$offset <- cumsum(c(0, width))[seq_len(nvar)]
  o <- order(npos)
  if (!identical(npos, v$offset) &&
      identical(npos[o], cumsum(c(0, width[o]))[seq_len(nvar)]))
    v$offset <- npos
  # Formats without their width ("DATE9." -> "DATE"), as in .sas7bdat files
  v$format <- sub("[0-9]*[.][0-9]*$", "", v$format)
  if (anyDuplicated(v$name)) {
    v$name <- make.unique(v$name, sep = "_")
    warning("duplicate variable names in '", basename(file), "' made unique",
            call. = FALSE)
  }
  m$vars <- v
  m
}

# Text in a header: without padding, and in UTF-8 (see sb_utf8())
xpt_text <- function(b) {
  b[b == as.raw(0L)] <- as.raw(32L)
  x <- sub(" +$", "", rawToChar(b), useBytes = TRUE)
  if (any(b > as.raw(127L))) {
    Encoding(x) <- "bytes"
    x <- sb_utf8(x, "unknown")
  }
  x
}
