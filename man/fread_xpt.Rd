\name{fread_xpt}
\alias{fread_xpt}
\title{Fast Read of SAS Transport Files (.xpt)}
\description{
\code{fread_xpt} is a fast reader for SAS transport files (\code{.xpt}, also
called XPORT files), the format in which NHANES data, for example, are
distributed. It reads the file into a \code{data.table}, and is modeled on
\code{\link{fread_sas}}: the arguments, and the rules for dates, factors and
variable names, are the same. For numeric data it is about 12 times faster than
\code{\link[haven]{read_xpt}} in the haven package (see Speed, below).

\code{\link{sas_vars}} lists the variables in a transport file.
}
\usage{
fread_xpt(file, cols = NULL, n_max = Inf, dates = TRUE,
          labels = TRUE, batch_mb = 64,
          nthreads = data.table::getDTthreads(),
          factor_levels = 10, member = NULL, trailing = TRUE)
}
\arguments{
  \item{file}{Path to a \code{.xpt} file on your computer (not a web address;
    see the examples), or to a \code{.zip} file that holds \code{.xpt} files
    (see Zip files, in Details).}
  \item{cols}{Character vector of the variables to read, in the order wanted
    in the result. \code{NULL} (the default) reads all variables. Names must
    match exactly, including case; most transport files have names in upper
    case.}
  \item{n_max}{Maximum number of rows to read.}
  \item{dates}{If \code{TRUE}, numeric variables with a SAS date, datetime or
    time format become \code{Date}, \code{POSIXct} (UTC) or
    \code{hms}/\code{difftime}. If \code{FALSE}, they are returned as numbers:
    days or seconds since 1 January 1960.}
  \item{labels}{If \code{TRUE}, SAS variable labels are kept as a
    \code{"label"} attribute on each column.}
  \item{batch_mb}{Approximate memory, in MB, used for each batch of rows read
    from the file. The result does not depend on it.}
  \item{nthreads}{Number of threads used to read the file and to decode numeric
    variables and factors. The default follows data.table's setting (see
    \code{data.table::setDTthreads()}). The result is the same for any number of
    threads.}
  \item{factor_levels}{Character variables with \code{factor_levels} (default 10,
    at most 10,000) or fewer distinct values are returned as factors,
    and those with more as character. Use 0 to return all character
    variables as character.}
  \item{member}{Only for a \code{.zip} file that holds more than one
    \code{.xpt} file: the name of the one to read, for example
    \code{"bmx.xpt"} or just \code{"bmx"}, or \code{"all"} to read them all
    into a named list.}
  \item{trailing}{If \code{TRUE} (the default), blanks at the end of a file name
    do not matter: \code{"LLCP2025.XPT"} also finds a file called
    \code{"LLCP2025.XPT "}, as in CDC's BRFSS data, whether on disk or in a
    \code{.zip} file. A file with exactly the name given is always used first.
    If \code{FALSE}, there is an error if no file has exactly that name.}
}
\details{
See the Details of \code{\link{fread_sas}} for factors, variable names,
missing values, repeated text and threads, which work in the same way here.

\strong{Supported:} version 5 and 6 transport files (made with SAS's XPORT engine)
and version 8 and 9 files (made with its \code{\%LOC2XPT} macro), which can have
variable names of up to 32 characters, long labels, and character variables
longer than 200 bytes; numeric variables of any storage length (2 to 8 bytes).

\strong{Not supported:} files made with PROC CPORT, which often have the
extension \code{.cpt} but sometimes \code{.xpt}. These give an error that says
so. They can be read only in SAS, with PROC CIMPORT.

Zip files: \code{fread_xpt("filexpt.zip")} unzips the \code{.xpt} file in
\code{filexpt.zip} to R's temporary folder (see \code{\link{tempdir}}), reads
it, and deletes the unzipped copy, also if there is an error. The zip file is
not changed. The temporary folder needs enough space for the unzipped file, and
the whole file is unzipped even if only some variables or rows are read, so
unzip a large file yourself if you will read it several times. Files of other
kinds in the zip file are ignored.

If the zip file holds more than one \code{.xpt} file, use \code{member}; without
it, there is an error that lists the files. The name can be given with or without
its folder and \code{.xpt}, and in upper or lower case, if that fits only one
file. With \code{member = "all"}, the other arguments apply to every file, so
the variables in \code{cols} must be in all of them. The files are unzipped one
at a time. (To read just a file that is itself called \code{all.xpt}, use
\code{member = "all.xpt"}.)

The size and checksum of the data are compared with those
stated in the zip file, which R's own \code{\link{unzip}} does not do, so a
damaged zip file gives an error and not wrong values. Zip files that are
protected by a password cannot be read.

Numbers: transport files store numbers in the format of IBM mainframes, which
can hold up to 3 more bits than R's numbers. As in SAS's published conversion
program and in haven, these bits are dropped.

Number of rows: most transport files do not state it, so it is worked out from
the size of the file. This has three consequences:
\itemize{
  \item Files are padded with blanks to a multiple of 80 bytes. If all
  variables are character and a row is shorter than 80 bytes, blank rows at the
  very end of the data cannot be told from this padding, and up to 79 bytes of
  them are dropped.
  \item A file that was cut short exactly between two rows, for example by an
  incomplete download, cannot be recognized. If it was cut anywhere else there is
  an error.
  \item A file can hold more than one dataset. Only the first is read, with a
  warning.
}

Text: transport files do not name their text encoding. Text that is valid
UTF-8 is read as such, and other text is converted from Windows-1252.

Speed: for 2 million rows, haven 2.6.0 took 4.3 s for 9 numeric variables and
4.3 s for 3 character variables; \code{fread_xpt} took 0.35 s and 0.6 s, using
one thread and \code{factor_levels = 0}, on a 2-core Linux machine. Most NHANES
files have about 10,000 rows, and are read in a fraction of a second by either
function.

Large files: \code{fread_xpt} can also read the much larger files of the NHANES
physical activity monitor. The one for 2005-2006, \code{PAXRAW_D.zip}, has
74,874,095 rows and 9 variables, and is 449 MB zipped and about 3.7 GB unzipped.
It can be read without unzipping it first (see the examples); this took 8.5 s on an
M6 Mac mini, using 10 threads. Whether or not the file is unzipped first, the
result takes up 5.4 GB of memory, and up to about 1.5 times that is needed while it
is read.

Limited memory: if a large file needs more memory than your computer has, try
reading only the variables you need, with \code{cols}, and increasing
\code{factor_levels} to, for example, 100. A numeric variable takes 8 bytes per
row; a character variable also takes 8, plus the space for its distinct values,
but only 4 if it is read as a factor. See the Details of \code{\link{fread_sas}}
for some cautions about factors.
}
\value{
A \code{data.table} with one column per variable: \code{double} for numeric
variables (or \code{Date}, \code{POSIXct} or \code{hms}/\code{difftime}, see
\code{dates}) and \code{character} for character variables (or \code{factor},
see \code{factor_levels}). For a \code{.zip} file that holds more than one
\code{.xpt} file, \code{member = "all"} gives a list of these, named after the
files (without \code{.xpt}).
}
\section{Development}{
Like \code{\link{fread_sas}}, \code{fread_xpt} was developed with extensive use of
Claude (Anthropic), an AI model, in December 2026. Its results were identical to
those of \code{haven::read_xpt} (haven 2.6.0) for the NHANES transport files in
the pandas test suite, and for files written by haven in versions 5 and 8. The
compiled code was also run, on Linux, on 12,000 randomly damaged transport files
under AddressSanitizer and UndefinedBehaviorSanitizer, and on 300 under
ThreadSanitizer, with no crash and no error detected.
}
\references{
SAS Institute Inc. The record layout of a data set in SAS transport (XPORT)
format. Technical papers TS-140 (versions 5 and 6) and Record Layout of a SAS
Version 8 or 9 Data Set in SAS Transport Format.
}
\seealso{
\code{\link{fread_sas}} for \code{.sas7bdat} files, \code{\link{sas_vars}}, and
\code{\link[haven]{read_xpt}} in the haven package.
}
\examples{
# A small file made from the first 500 rows of NHanes
f <- system.file("extdata", "nhanes_sample.xpt", package = "cdcanthro")

sas_vars(f)

d <- fread_xpt(f)
d
attr(d$wt, "label")

# Read some variables, then compute CDC z-scores
d <- fread_xpt(f, cols = c("sex", "agedays", "wt", "ht"))
d[, agemos := agedays / 30.4375]
out <- cdc_z(d, age = agemos, wt = wt, ht = ht)
head(out)

\dontrun{
# A file on the web must be downloaded first; mode = "wb" is needed on Windows
f <- tempfile(fileext = ".xpt")
download.file("<web address of the .xpt file>", f, mode = "wb")
d <- fread_xpt(f)

# A zipped transport file
d <- fread_xpt("filexpt.zip")

# A zip file that holds demo.xpt and bmx.xpt
bmx <- fread_xpt("nhanes.zip", member = "bmx")
l <- fread_xpt("nhanes.zip", member = "all")     # a list: l$demo and l$bmx

# 75 million rows: the NHANES 2005-2006 physical activity monitor (449 MB)
options(timeout = 3600)       # the default, 60 seconds, is too short for this
download.file(paste0("https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2005/",
                     "DataFiles/PAXRAW_D.zip"), "PAXRAW_D.zip", mode = "wb")
pax <- fread_xpt("PAXRAW_D.zip")
# Or only some of the variables, which needs less memory
pax <- fread_xpt("PAXRAW_D.zip", cols = c("SEQN", "PAXDAY", "PAXHOUR", "PAXINTEN"))
}
}
\keyword{IO}
\keyword{file}
