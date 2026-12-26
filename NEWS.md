# cdcanthro 0.8.0

* To install the development version from GitHub, use the remotes package:

  ```r
  # install.packages("remotes")   # if remotes is not installed
  remotes::install_github("CDC-DNPAO/cdcanthro")
  ```

  This builds the package from source, so it needs a C++ compiler: Rtools on
  Windows, or Apple's command-line tools (xcode-select --install) on macOS. To
  return to the released version, use install.packages("cdcanthro").
* New fread_sas() ("fast read SAS") reads SAS data files (.sas7bdat) into a
  data.table, decoding whole pages of rows at once in compiled C++. The file
  is read and numeric variables are decoded by several threads (nthreads,
  which follows data.table's thread setting; the result does not depend on
  it). For numeric data it is many times faster than haven::read_sas() (on a
  2-million-row file with 9 numeric variables, about 9 times faster with one
  thread). It reads files from any platform
  (32- and 64-bit, either byte order), converts date, datetime and time
  formats as haven does, and keeps variable labels. Variable names that are
  not syntactic in R get a leading ".": names starting with "_" (_TYPE_
  becomes ._TYPE_) and R's reserved words (if becomes .if). Character
  variables with 10 or fewer distinct values are returned as factors; change
  the limit with factor_levels (0 for no factors). For other character
  variables, each distinct value is made into an R string only once, which is
  faster when values repeat, such as IDs of children with several visits (on a
  file with 20 million rows and 2 million IDs, about 3 times faster than haven
  with the rows in random order). Files compressed with COMPRESS=CHAR (RLE) or
  COMPRESS=BINARY (RDC) are decompressed in compiled code, on several threads
  (on a 2-million-row file, about 3 times faster than haven with all
  variables, and about 7 times with only the numeric ones). It decodes only what the
  open-source readers ReadStat, pandas and Parso agree on; anything else, such
  as rows that SAS moved or deleted, or a row that does not decompress
  exactly, is read with haven::read_sas() if haven is installed. Every value
  taken from the file is checked before use, so a damaged file gives an error,
  not a crash. New sas_vars() lists a file's variables without reading the
  data. haven is a new suggested package.
* New fread_xpt() reads SAS transport files (.xpt), the format of NHANES data,
  into a data.table. It is modeled on fread_sas() and uses the same compiled
  decoder, so dates, labels, factors and variable names are treated in the same
  way. On a 2-million-row file with 9 numeric variables it is about 12 times
  faster than haven::read_xpt() with one thread. Version 5 and version 8 files
  are supported; PROC CPORT files are not. The file can also be a .zip file; if
  this holds several .xpt files, the member argument chooses one, or
  member = "all" reads them into a named list. The checksum in the zip file is
  verified, which R's unzip() does not do. Files whose name ends in a blank, as
  in CDC's BRFSS data ("LLCP2025.XPT "), are found without it, unless
  trailing = FALSE. sas_vars() also lists the
  variables of these files.
* cdc_z() now includes a child aged 730 days (2.0 years). With age in months
  = days / 30.4375, this child is 23.98 months old, just under the 24-month
  lower limit of the CDC charts, and previously got NA. The age is used as
  given (it is not changed to 24.0); the reference values are interpolated at
  23.98 months. For gradual_z(), the CDC weight in the blend (weighted average)
  is 0 at 730 days, so this child's gradual z-score equals the WHO z-score.
* cdc_z() now uses the log form of the LMS equation, log(X/M)/S, only when
  |L| < 1e-6; previously it used |L| < 0.01, as in the CDC SAS program. Only
  height is affected (L for weight and BMI is never near 0 in the CDC tables).
  For 1e-6 <= |L| < 0.01, which occurs at about 32.1-32.3 and 39.5-39.6 months
  for boys and 57.3-58.2 and 101.6-103.0 months for girls, height z-scores can
  differ from those of the CDC SAS program; in the 10,000-child SAS test data
  the largest differences are 0.0014 for haz and 0.006 for hap. For
  comparison, the sitar package (version 1.5.0) never uses the log form: its
  zLMS() and cLMS() functions, which LMS2z() calls, replace L == 0 with 1e-7
  and always use the Box-Cox formula. who_z() also always uses the Box-Cox
  formula; the smallest |L| in the WHO tables is 1e-4 (weight-for-age) and
  3e-4 (BMI-for-age).
* z-scores and modified z-scores in cdc_z() and who_z() are now computed in compiled
  code (results unchanged).
* gradual_z() now returns the WHO z-score for a child aged exactly 730 days even
  if the CDC z-score is missing, as documented; previously this gave NA. It also
  keeps the row names of a data.frame, as cdc_z() and who_z() do.

# cdcanthro 0.7.0 (2026-12-05)

* Percentiles in cdc_z() are now computed by a small compiled C++ routine,
  so installing from source requires a C++ compiler; CRAN binaries are
  unaffected. The percentiles differ from those based on stats::pnorm() by at
  most 2.2e-16 (absolute); z-scores are unchanged.
* The routine is multithreaded with OpenMP when available. A configure script
  tests whether OpenMP works when the package is installed and turns it on if
  it does, including on macOS, where it links to the OpenMP runtime included
  with CRAN's R. Otherwise the package is built single-threaded. The number of
  threads follows data.table::getDTthreads() and can be changed with
  data.table::setDTthreads(); results are identical for any number of threads.
* Missing BMI values are now calculated from weight and height (cdc_z) or
  weight and length/height (who_z) when a BMI column is supplied but has NAs
  (e.g., NHANES, where BMI is missing for children under 2 years). Supplied
  BMI values are used as given, and the input BMI column is returned unchanged.
* Faster: the weight-for-length lookup in who_z() now uses the same
  index-based method as the age lookups.
* cdc_z() and who_z() now warn about likely mistakes in age units (e.g., age
  in days for cdc_z()).
* Recreated the WHO LMS files to match the current WHO website. There are now
  4 to 5 decimal places for each value, while the older version had > 12. The
  reference data on the WHO website was changed at some point. The largest
  change in any L, M, or S value is 3.8e-6, so z-score differences from 0.6.0
  are negligible. A comparison of who_z() output with that of the anthro
  package is included in testthat.
* Formatting and editing changes, including suggested outlier cutpoints for
  the CDC modified z-scores.

# cdcanthro 0.6.0 (2026-11-16)

* Unrecognized sex codes now produce a warning that reports how many rows were
  affected and which values were seen; those rows get NA as before. Text codes
  are matched as whole words (m, male, b, boy, f, female, g, girl, and their
  plurals, in any case) rather than by first letter, so a value such as "Masc"
  is now NA with a warning instead of being read as male.
* who_z() warns when agedays is negative; those rows get NA as before.
* cdc_z(): the log form of the z-score used when |L| < 0.01 (CDC SAS
  convention) now applies to height only. L for weight is never within 0.19 of
  zero in the CDC tables, so no weight z-score changes.
* The reference-table lookup in cdc_z() and who_z() is now done by index
  rather than a join, which uses less memory on large data. No computed value
  changes; the regression and SAS-comparison tests are unchanged.
* Documentation: the help pages for cdc_z(), who_z() and gradual_z() have been
  rewritten with new examples; all_vars outputs, the WHO adjustment beyond
  +/-3 SD, and the modified z-scores are now described; NHanes and
  who_ref_data document every column; a README was added. The Hales et al.
  (2022) NCHS report on extended BMI metrics is cited alongside Wei et al.
* The package source is now on GitHub (https://github.com/CDC-DNPAO/cdcanthro);
  please report problems at https://github.com/CDC-DNPAO/cdcanthro/issues.
* The SAS validation fixture was reduced from 100,000 to 10,000 children,
  cutting the package size from 8.3 MB to 1.2 MB.

# cdcanthro 0.5.0 (2026-10-30)

* Zero and negative measurements now become NA rather than producing Inf or nonsense values.
* Fewer warnings and messages
* Stricter input checks, such as when one column, cdc_z(data, age, ht), is passed for 
  two measures
* A test suite now exists

# cdcanthro 0.4.0 (2026-08-30)

* Add two new functions to the package, who_z and gradual_z. 
* who_z calculates z-scores based on the WHO growth standards for 
  children up to 1826 days (5 years). The CDC recommendation is to use the WHO charts 
  for children under age 2.0 years, and then to use the CDC charts for older children. 
  This can result in a discontinuity at age 2.0 years, when the reference standard 
  changes from WHO to CDC.  
* gradual_z smooths z-scores between ages 2.0 and 5.0 years using a 
  weighted average of the WHO and CDC z-scores, reducing the discontinuity at age 2.0 years.
  Daymont C, et al. Creation and Evaluation of New Growth Charts With a Gradual Transition From 
  WHO to CDC Values. Pediatrics 2025;156(3): e2025070697.
* Modified all functions so that arguments can be quoted or unquoted
* Added a sex_code argument to cdc_z and who_z that may be useful for people using 0/1 for
  coding sex
* Also note that the cdcanthro function will be phased out in the future, and calling   
  cdcanthro() now gives a warning. The new name is cdc_z.

# cdcanthro 0.3.0

* Added logarithmic form of the z-score calculation when |L| < 0.01, to
  match the CDC SAS implementation for weight and height. BMI_L never approaches 0.
* Fixed documentation formatting for DOIs in references.
* If input data has ages outside the reference range [24,240 months), the function
  warns about this and gives the N. These rows are kept in the output.
