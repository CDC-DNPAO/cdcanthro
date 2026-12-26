\name{fread_sas}
\alias{fread_sas}
\alias{sas_vars}
\title{Fast Read of SAS .sas7bdat Data Files}
\description{
\code{fread_sas} is a fast reader for SAS data: it reads a SAS data file
(\code{.sas7bdat}) into a \code{data.table}. Many datasets with weight, height, and
BMI values are SAS data sets, and this reader quickly converts these datasets into
R data.tables. \code{fread_sas} stands for
\dQuote{fast read SAS}, after data.table's \code{fread}.
It decodes whole pages of rows at once in compiled code, using several
threads for reading the file and decoding numeric variables. It is
particularly fast for data sets made up mainly of numeric variables, where
it is many times faster than \code{\link[haven]{read_sas}} in the haven
package (see Speed, below). Reading only the variables that are needed
(\code{cols}) is faster still.

\code{sas_vars} lists the variables in a file (name, type, width,
format and label) without reading any data. It also accepts SAS transport files
(\code{.xpt}), which are read with \code{\link{fread_xpt}}; most of these do
not state their number of rows, so \code{sas_vars} looks through the whole file to
count them.
}
\usage{
fread_sas(file, cols = NULL, n_max = Inf, dates = TRUE,
          labels = TRUE, batch_mb = 64, fallback = TRUE,
          nthreads = data.table::getDTthreads(),
          factor_levels = 10)

sas_vars(file, member = NULL, trailing = TRUE)
}
\arguments{
  \item{file}{Path to a \code{.sas7bdat} file (for \code{sas_vars}, also a
    \code{.xpt} file, or a \code{.zip} file that holds one or more).}
  \item{cols}{Character vector of the variables to read, in the order wanted
    in the result. \code{NULL} (the default) reads all variables. Names must
    match exactly, including case. A variable whose name is changed in R (see
    Variable names, in Details) can be given by either name, e.g.
    \code{"_TYPE_"} or \code{"._TYPE_"}.}
  \item{n_max}{Maximum number of rows to read.}
  \item{dates}{If \code{TRUE}, numeric variables with a SAS date format
    (e.g. \code{DATE9.}, \code{MMDDYY10.}) become \code{Date}, those with a
    datetime format (e.g. \code{DATETIME20.}) become \code{POSIXct} in UTC,
    and those with a time format (e.g. \code{TIME8.}) become a
    \code{difftime} of seconds with class \code{hms}. The formats recognized
    are those recognized by haven. If \code{FALSE}, these variables are
    returned as numbers: days or seconds since 1 January 1960, as stored by
    SAS.}
  \item{labels}{If \code{TRUE}, SAS variable labels are kept as a
    \code{"label"} attribute on each column.}
  \item{batch_mb}{Approximate memory, in MB, used for each batch of pages
    read from the file (for compressed files, a quarter of this, because the
    rows take more room once decompressed). The result does not depend on
    it.}
  \item{fallback}{What to do with a file this function cannot decode (see
    Details). If \code{TRUE} and haven is installed, the file is read with
    \code{haven::read_sas()} and a message says so; otherwise there is an
    error.}
  \item{nthreads}{Number of threads used to read the file and to decode
    numeric variables. The default follows data.table's setting (see
    \code{data.table::setDTthreads()}), as elsewhere in cdcanthro. The
    result is the same for any number of threads.}
  \item{factor_levels}{Character variables with \code{factor_levels} (default 10,
    at most 10,000) or fewer distinct values are returned as factors,
    and those with more as character. Use 0 to return all character
    variables as character. See Factors, in Details.}
  \item{member}{Only for a \code{.zip} file that holds more than one
    \code{.xpt} file: the name of one of these, or \code{"all"} for a named list
    with the variables of each (see \code{\link{fread_xpt}}).}
  \item{trailing}{If \code{TRUE}, blanks at the end of the file name do not matter
    (see \code{\link{fread_xpt}}).}
}
\details{
SAS does not publish the sas7bdat format. The parser is written in R and C++ and
does not compile or link to ReadStat, but its handling of the file layout is based on
that worked out in ReadStat (Evan Miller, \url{https://github.com/WizardMac/ReadStat}),
the Parso Java library, and pandas. The lists of SAS date, time and datetime formats are
taken from haven. Compressed files are decompressed following the rules on
which ReadStat, pandas and Parso agree; where they differ, the file is read
with \code{haven::read_sas()}, which uses ReadStat. The function was tested on files made by SAS on 32- and 64-bit systems with
both byte orders.

\strong{Supported:} uncompressed files from any platform; numeric variables
of any storage length, both the usual 8 bytes and the 2 to 7 bytes that a SAS
\code{LENGTH} statement can set (see \code{width} in the result of
\code{sas_vars}); character variables of any length; files in which
rows were deleted (deleted rows are left out of the result); and files
compressed with \code{COMPRESS=CHAR} (RLE) or \code{COMPRESS=BINARY} (RDC).

A numeric variable stored in fewer than 8 bytes has lost the low-order bytes
of its value when SAS wrote the file; they are read back as zeros, as SAS and
haven do. Whole numbers survive exactly up to 8,192 in 3 bytes and 2,097,152
in 4 bytes, but fractions lose precision: 17.3 stored in 4 bytes is read as
17.29998779.

\strong{Compressed files:} in a compressed file each row is compressed
separately, and \code{fread_sas} decompresses the rows in compiled code, on
several threads, then decodes them as it decodes uncompressed rows. SAS does
not publish its compression methods, and the open-source readers differ on a
few rarely used codes, so \code{fread_sas} does not guess: it decodes only
what ReadStat, pandas and Parso agree on, and checks that every row
decompresses to exactly the row length, using all of its compressed bytes,
and (when all rows are read) that the number of rows found matches the
file's header. Anything else is read with \code{haven::read_sas()} instead,
with a message saying why: rows that SAS moved or marked as deleted,
compression codes on which the readers differ, a row that does not
decompress exactly, or any other unusual layout. \code{attr(sas_vars(file),
"compression")} is \code{"none"}, \code{"RLE"} or \code{"RDC"}; some of
the reasons for passing a file to haven are found only while reading it.

\strong{Not decoded:} the rare uncompressed files that store rows inside
their metadata, compressed files in the cases above, and compression methods
other than RLE and RDC. These are recognized and, with \code{fallback = TRUE}
and haven installed, read with \code{haven::read_sas()}, at haven's speed.
\code{attr(sas_vars(file), "unsupported")} shows whether a file is one of
these, as far as can be told without reading the data; it is \code{NULL} for
other files.

Variable names: SAS allows some variable names that are not valid in
R, and these get a leading \code{"."} so they can be used without
backticks: names starting with an underscore (e.g. \code{_TYPE_} and
\code{_FREQ_} from PROC MEANS become \code{._TYPE_} and \code{._FREQ_})
and names that are R's reserved words, such as \code{if}, which becomes
\code{.if}. Reserved words are case-sensitive in R, so names such as
\code{If} or \code{na} are not changed. Other names are kept exactly as
stored in the file. \code{sas_vars} lists the names as stored in the
file.

Missing values: every SAS missing value, including the special missing
values \code{.A} to \code{.Z} and \code{._}, becomes \code{NA}. Blank
character values become \code{""}.

Speed: \code{fread_sas} is particularly fast for data sets made up mainly
of numeric variables. Numbers are decoded a whole column at a time, by
several threads, whereas text must be turned into R strings one value at a
time, on one thread. Timings for files of 2 million rows, against
\code{haven::read_sas} (haven 2.6.0), with \code{fread_sas} on one thread
and \code{factor_levels = 0}:
\tabular{lrrr}{
  \strong{Per column} \tab \strong{haven} \tab \strong{fread_sas} \tab \strong{Faster}\cr
  Numeric \tab 0.32 s \tab 0.04 s \tab 9 times\cr
  Character, 3 distinct values \tab 0.63 s \tab 0.10 s \tab 7 times\cr
  Character, all values distinct \tab 3.3 s \tab 2.3 s \tab 1.5 times\cr
}
So 9 numeric variables took 2.9 s with haven and 0.3 s with
\code{fread_sas}, while the same file with a 2-million-value character ID
as well took 6.5 s and 1.9 s. Unneeded character variables can be omitted
with \code{cols}. (Absolute times depend on the computer; these are from a
2-core Linux machine.)

On an M6 Mac mini, reading a sas7bdat file with 2.6 million rows, 60 numeric
and 56 character variables took 50 s with \code{haven::read_sas}, 4 s with
\code{fread_sas(data, nthreads = 1, factor_levels = 0)}, and 2 s with
\code{fread_sas(data, nthreads = 8, factor_levels = 10)}; these times
include reading from disk.

Files compressed by SAS: a 2-million-row file with 10 numeric and 3 character
variables took 7.9 s (\code{COMPRESS=CHAR}) and 8.8 s
(\code{COMPRESS=BINARY}) with haven, and 2.7 s and 2.8 s with
\code{fread_sas} (2 threads); its 10 numeric variables alone took 3.2 s and
3.6 s with haven and 0.4 s and 0.5 s with \code{fread_sas}.

The performance of fread_sas can be substantially improved by keeping
only the subset of SAS character variables that are needed for an analysis.

Factors: by default, character variables with 10 or fewer distinct values
are returned as factors, and all others as character. Change the limit with
\code{factor_levels}, e.g. \code{factor_levels = 100}; use \code{factor_levels = 0}
to get no factors. Factors use less memory than character variables and are
somewhat faster to read. For a file of 800,000 rows with 66 numeric
and 50 character variables, 47 of them with 50 or fewer distinct values,
the time was 3.5 s with no factors and 3.2 s with
\code{factor_levels = 100} (2 threads). Levels are sorted, and a blank
value is the level \code{""}, not \code{NA}. Some cautions:
\itemize{
  \item Whether a variable becomes a factor depends on the data, so the same
  variable can be a factor in one file and character in another.
  \item If the values are digits (e.g. \code{"01"}, \code{"13"}),
  \code{as.numeric(x)} on a factor returns the level numbers, not the
  values. Use \code{as.numeric(as.character(x))}.
}

Limited memory: if a large file needs more memory than your computer has, try
reading only the variables you need, with \code{cols}, and increasing
\code{factor_levels} to, for example, 100. A numeric variable takes 8 bytes per
row; a character variable also takes 8, plus the space for its distinct values,
but only 4 if it is read as a factor. For example,
\code{fread_sas(f, cols = c("id", "sex", "wt"), factor_levels = 100)}. The
cautions about factors above apply.

Repeated text: for character variables that are not factors, each distinct value
is made into an R string only once, so variables with values that repeat, such
as a child's ID in a file with several visits per child, are read faster.

Threads: the pages are read from the file by up to \code{nthreads}
threads (one per 8 MB of each batch; on Windows the file is read by a single
thread), and numeric variables are decoded by up to \code{nthreads}
threads, as are character variables read as factors. Other character variables
are decoded by one thread, because R creates strings one at a time;
files with many distinct character
values gain little from more threads. Multithreading needs OpenMP; without
it, everything runs on one thread. See
\url{https://github.com/CDC-DNPAO/cdcanthro#multi-threading}.

Text: trailing blanks are removed and text is converted from the file's
encoding (recorded in the file; see \code{attr(sas_vars(file),
"encoding")}) to UTF-8.

Damaged files: every count, offset and length read from the file is checked
before it is used, in R and again in the compiled code, so a damaged or
truncated file gives an error beginning \dQuote{corrupt file:} rather than
a crash or wrong values. Damage that leaves the file's structure intact
(a changed value, or a compressed row that still decompresses to the right
length) cannot be detected, by this function or by haven, because SAS
files carry no checksums.

Differences from \code{haven::read_sas()}: the result is a
\code{data.table} rather than a tibble; special missing values are plain
\code{NA} rather than tagged \code{NA}s; character variables with few
distinct values are factors (unless \code{factor_levels = 0}); deleted rows are dropped (haven
2.5 and earlier return them); and value labels from a format catalog
(\code{.sas7bcat}) are not read.
}
\value{
\code{fread_sas} returns a \code{data.table} with one column per
variable: \code{double} for numeric variables (or \code{Date},
\code{POSIXct} or \code{hms}/\code{difftime}, see \code{dates}) and
\code{character} for character variables (or \code{factor}, see
\code{factor_levels}).

\code{sas_vars} returns a \code{data.frame} with columns \code{name},
\code{type} (\code{"double"} or \code{"character"}), \code{width} (bytes),
\code{format} and \code{label}. Its attributes \code{rows} and
\code{encoding} give the number of rows and the file's text encoding,
\code{compression} is \code{"none"}, \code{"RLE"} (\code{COMPRESS=CHAR})
or \code{"RDC"} (\code{COMPRESS=BINARY}), and the attribute
\code{unsupported} is present for files that \code{fread_sas} passes to
haven. Note that
\code{all.equal(haven::read_sas output, fread_sas output)} is not TRUE because
(1) \code{read_sas} returns a tibble and \code{fread_sas} returns a data.table
and (2) \code{read_sas} attaches a meta object (SAS format, width, etc.) to each column.
Use \code{all.equal(..., check.attributes=FALSE)}.
}

\section{Development}{
\code{fread_sas} was developed with extensive use of Claude Opus 5.5
(Anthropic), an AI model, in December 2026. Claude wrote most of the R and C++
code, and the tests from the maintainer's specifications;
David Freedman reviewed the changes, tested the function on his own data, and
is responsible for the code. Results were checked against haven::read_sas()
(haven 2.5.4) and against
expected values published with the pandas test files. During development
the compiled code was also run, on Linux, on 12,000 randomly damaged copies
of the test files under AddressSanitizer and UndefinedBehaviorSanitizer, and
on 600 under ThreadSanitizer (tools that detect memory and threading errors),
with no crash and no error detected. The decoding of compressed files was
added in the same way. Its results were identical to haven's on all 33
compressed files in the test collections of pandas, Parso and ReadStat that
haven can read, and on 2-million-row files compressed both ways; the five
other compressed files in those collections were passed to haven. Its compiled
code was run on 12,000 randomly damaged compressed files under
AddressSanitizer and UndefinedBehaviorSanitizer, and under ThreadSanitizer
with LLVM's OpenMP checker (Archer), with no crash and no error detected in
cdcanthro's code.
}
\seealso{
\code{\link{fread_xpt}} for SAS transport files (\code{.xpt}), and
\code{\link[haven]{read_sas}} in the haven package, which also reads
format catalogs and the files that \code{fread_sas} passes to it.
}
\examples{
# A small file made from the first 500 rows of NHanes
f <- system.file("extdata", "nhanes_sample.sas7bdat", package = "cdcanthro")
# somewhat similar to f <- "~/Library/R/arm64/4.6/library/cdcanthro/extdata/nhanes_sample.sas7bdat"

sas_vars(f)

d <- fread_sas(f, factor_levels = 10)
d
attr(d$wt, "label")

# If you want to convert factors in a data.table back to character variables:
# dt[, names(.SD) := lapply(.SD, as.character), .SDcols = is.factor]

# Read only some variables, and only the first 10 rows
fread_sas(f, cols = c("sex", "agedays", "wt", "ht"), n_max = 10)

# Then compute CDC z-scores (exact age in months from age in days)
d <- fread_sas(f, cols = c("sex", "agedays", "wt", "ht"))
d[, agemos := agedays / 30.4375]
out <- cdc_z(d, age = agemos, wt = wt, ht = ht)
head(out)

\dontrun{
# Compare with haven: d1 from read_sas, d2 from fread_sas (no factors)
d1 <- haven::read_sas(f)
d2 <- fread_sas(f, factor_levels = 0)
all.equal(d1, d2, check.attributes = FALSE)
}
}
\keyword{IO}
\keyword{file}
