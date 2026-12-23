\name{fread_sas}
\alias{fread_sas}
\alias{sas7bdat_vars}
\title{Fast Read of SAS Data Files (.sas7bdat)}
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

\code{sas7bdat_vars} lists the variables in a file (name, type, width,
format and label) without reading any data.
}
\usage{
fread_sas(file, cols = NULL, n_max = Inf, dates = TRUE,
          labels = TRUE, batch_mb = 64, fallback = TRUE,
          nthreads = data.table::getDTthreads(),
          factor_max = 0)

sas7bdat_vars(file)
}
\arguments{
  \item{file}{Path to a \code{.sas7bdat} file.}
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
    read from the file. The result does not depend on it.}
  \item{fallback}{What to do with a file this function cannot decode (see
    Details). If \code{TRUE} and haven is installed, the file is read with
    \code{haven::read_sas()} and a message says so; otherwise there is an
    error.}
  \item{nthreads}{Number of threads used to read the file and to decode
    numeric variables. The default follows data.table's setting (see
    \code{data.table::setDTthreads()}), as elsewhere in cdcanthro. The
    result is the same for any number of threads.}
  \item{factor_max}{If greater than 0 (at most 10,000), character variables
    with \code{factor_max} or fewer distinct values are returned as factors,
    and those with more as character. The default, 0, returns all character
    variables as character. See Factors, in Details.}
}
\details{
SAS does not publish the sas7bdat format. The function follows the layout
used by the ReadStat C library (which haven uses) and by other open-source
readers, and was tested on files made by SAS on 32- and 64-bit systems with
both byte orders.

\strong{Supported:} uncompressed files from any platform; numeric variables
of any storage length, both the usual 8 bytes and the 2 to 7 bytes that a SAS
\code{LENGTH} statement can set (see \code{width} in the result of
\code{sas7bdat_vars}); character variables of any length; and files in which
rows were deleted (deleted rows are left out of the result).

A numeric variable stored in fewer than 8 bytes has lost the low-order bytes
of its value when SAS wrote the file; they are read back as zeros, as SAS and
haven do. Whole numbers survive exactly up to 8,192 in 3 bytes and 2,097,152
in 4 bytes, but fractions lose precision: 17.3 stored in 4 bytes is read as
17.29998779.

\strong{Not decoded:} files saved with \code{COMPRESS=CHAR} or
\code{COMPRESS=BINARY}, and files that store rows inside their metadata.
These are recognized and, with \code{fallback = TRUE}, read with haven.
\code{attr(sas7bdat_vars(file), "unsupported")} shows whether a file is one
of these.

Variable names: SAS allows some variable names that are not syntactic in
R, and these get a leading \code{"."} so they can be used without
backticks: names starting with an underscore (e.g. \code{_TYPE_} and
\code{_FREQ_} from PROC MEANS become \code{._TYPE_} and \code{._FREQ_})
and names that are R's reserved words (\code{if}, \code{else},
\code{repeat}, \code{while}, \code{function}, \code{for}, \code{next},
\code{break}, \code{in}, \code{TRUE}, \code{FALSE}, \code{NULL},
\code{Inf}, \code{NaN}, \code{NA}, \code{NA_integer_}, \code{NA_real_},
\code{NA_character_} and \code{NA_complex_}; e.g. \code{if} becomes
\code{.if}). Reserved words are case-sensitive in R, so names such as
\code{If} or \code{na} are not changed. Other names are kept exactly as
stored in the file. \code{sas7bdat_vars} lists the names as stored in the
file.

Missing values: every SAS missing value, including the special missing
values \code{.A} to \code{.Z} and \code{._}, becomes \code{NA}. Blank
character values become \code{""}.

Speed: \code{fread_sas} is particularly fast for data sets made up mainly
of numeric variables. Numbers are decoded a whole column at a time, by
several threads, whereas text must be turned into R strings one value at a
time, on one thread. Timings for a file of 2 million rows, against
\code{haven::read_sas} (haven 2.5.4), with \code{fread_sas} on one thread:
\tabular{lrrr}{
  \strong{Per column} \tab \strong{haven} \tab \strong{fread_sas} \tab \strong{Faster}\cr
  Numeric \tab 0.21 s \tab 0.01--0.02 s \tab 10--20 times\cr
  Character, 3 distinct values \tab 0.44 s \tab 0.07 s \tab 6 times\cr
  Character, all values distinct \tab 1.42 s \tab 0.95 s \tab 1.5 times\cr
}
So 9 numeric variables took 2.0 s with haven and 0.2 s with
\code{fread_sas} (0.15 s with 2 threads), while the same file with a
2-million-value character ID as well took 4.7 s and 2.2 s. Character
variables that are not needed cost nothing to decode if they are left out
of \code{cols}. (Absolute times depend on the computer; these are from a
2-core Linux machine.)

The performance of fread_sas can be substantially improved by keeping
only the subset of SAS character variables that are needed for an analysis.

Factors: reading text as factors, e.g. with \code{factor_max = 100}, is
much faster when variables have few distinct values, because each value is
made into an R string only once. For a file of 800,000 rows with 66 numeric
and 50 character variables, 47 of them with 50 or fewer distinct values,
the time fell from 7.4 to 3.9 s (2 threads). Levels are sorted, and a blank
value is the level \code{""}, not \code{NA}. Two cautions:
\itemize{
  \item Whether a variable becomes a factor depends on the data, so the same
  variable can be a factor in one file and character in another.
  \item If the values are digits (e.g. \code{"01"}, \code{"13"}),
  \code{as.numeric(x)} on a factor returns the level numbers, not the
  values. Use \code{as.numeric(as.character(x))}.
}

On a Mac M6 Mini, converting a 2.6-million row SAS dataset with
60 numeric and 56 character variables took 60 s with \code{haven::read_sas}, 10 s
with \code{fread_sas(data, nthreads=8)}, and 7.5 s with
\code{fread_sas(data, nthreads=8, factor_max=100)};
these times include reading from disk.

Threads: the pages are read from the file by up to \code{nthreads}
threads (one per 8 MB of each batch; on Windows the file is read by a single
thread), and numeric variables are decoded by up to \code{nthreads}
threads, as are character variables read as factors (\code{factor_max}).
Other character variables are decoded by one thread, because R creates
strings one at a time; files with many long or distinct character
values gain little from more threads. Multithreading needs OpenMP; without
it, everything runs on one thread. See
\url{https://github.com/CDC-DNPAO/cdcanthro#multithreading}.

Text: trailing blanks are removed and text is converted from the file's
encoding (recorded in the file; see \code{attr(sas7bdat_vars(file),
"encoding")}) to UTF-8.

Damaged files: every count, offset and length read from the file is checked
before it is used, in R and again in the compiled code, so a damaged or
truncated file gives an error beginning \dQuote{corrupt file:} rather than
a crash or wrong values.

Differences from \code{haven::read_sas()}: the result is a
\code{data.table} rather than a tibble; special missing values are plain
\code{NA} rather than tagged \code{NA}s; deleted rows are dropped (haven
2.5 and earlier return them); and value labels from a format catalog
(\code{.sas7bcat}) are not read.
}
\value{
\code{fread_sas} returns a \code{data.table} with one column per
variable: \code{double} for numeric variables (or \code{Date},
\code{POSIXct} or \code{hms}/\code{difftime}, see \code{dates}) and
\code{character} for character variables (or \code{factor}, see
\code{factor_max}).

\code{sas7bdat_vars} returns a \code{data.frame} with columns \code{name},
\code{type} (\code{"double"} or \code{"character"}), \code{width} (bytes),
\code{format} and \code{label}. Its attributes \code{rows} and
\code{encoding} give the number of rows and the file's text encoding; the
attribute \code{unsupported} is present for files that
\code{fread_sas} passes to haven. Note that
\code{all.equal(haven::read_sas output, fread_sas output)} is not TRUE because
(1) \code{read_sas} returns a tibble and \code{fread_sas} returns a data.table
and (2) \code{read_sas} attaches a meta object (SAS format, width, etc.) to each column.
Use \code{all.equal(..., check.attributes=FALSE)} or
\code{waldo::compare(as.data.frame(d1), as.data.frame(d2), ignore_attr = "haven_meta")}.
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
with no crash and no error detected.
}
\seealso{
\code{\link[haven]{read_sas}} in the haven package, which also reads
compressed files and format catalogs.
}
\examples{
# A small file made from the first 500 rows of NHanes
f <- system.file("extdata", "nhanes_sample.sas7bdat", package = "cdcanthro")

sas7bdat_vars(f)

d <- fread_sas(f)
d
attr(d$wt, "label")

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
d2 <- fread_sas(f)
all.equal(d1, d2, check.attributes = FALSE)
}
}
\keyword{IO}
\keyword{file}
