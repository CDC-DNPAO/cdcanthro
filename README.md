# cdcanthro: standardized growth metrics from the CDC and WHO growth charts

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/cdcanthro)](https://CRAN.R-project.org/package=cdcanthro)
[![License: GPL-3](https://img.shields.io/badge/license-GPL--3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
<!-- badges: end -->

`cdcanthro` calculates sex- and age-standardized z-scores, percentiles and
related metrics for weight, height (or length), BMI and head circumference
in children, using the LMS (lambda-mu-sigma) method and the reference
tables of the CDC Growth Charts and the WHO Child Growth Standards. In addition to the growth chart functions, the `fread_sas()` function is 5 to 10 times faster than `haven::read_sas()` for reading many sas7bdat files. See `?fread_sas`.

Three growth chart functions:

| Function | Reference | Ages | Main outputs |
|:--------------|:-------------------|:-----------------|:---------------------------------------------|
| `cdc_z()` | 2000 CDC Growth Charts | 24 to < 240 months | `waz` (weight-for-age z), `haz`, `bmiz`, `bmip` (extended z-scores and percentiles for BMIs >= 95th percentile), `bmip95`, modified z-scores |
| `who_z()` | WHO Child Growth Standards 2006 | 0 to 1826 days (5 y) | `who_waz`, `who_lhaz`, `who_bmiz`, `who_wflz`, `who_headcz`, plus biologically-implausible-value flags |
| `gradual_z()` | Daymont et al. 2025 | 2 to 5 years | `grad_waz`, `grad_haz`, `grad_bmiz`: weighted averages of the WHO and CDC z-scores that removes the jump at age 2 |

CDC recommends the WHO standards under 24 months and the CDC charts from
24 months. Switching references on a child's second birthday creates a
discontinuity -- a girl weighing 9.9 kg is at the WHO 11th percentile the
day before her second birthday and at the CDC 2nd percentile the day
after. `gradual_z()` blends the two z-scores linearly between 2 and 5
years so the transition is continuous.

`cdc_z()` reproduces the output of the CDC SAS program, including the
extended BMI metrics of Wei et al. (2020) and Hales et al. (2022) for
children with obesity, and is checked against SAS output in the package
tests. The functions are written with `data.table` so they're fast even
in very large (eg, 100 M records) datasets. 

`fread_sas()` ("fast read SAS") reads SAS data files (.sas7bdat) into a
data.table using compiled C++. The function can also use OpenMP multi-threading for
numeric variables and SAS character variables are converted to factors with the
factor_levels argument. Character variables with values that repeat, such as IDs, are also read quickly. 
`fread_sas()` is about 10 times faster than `haven::read_sas()` for numeric data.
`fread_xpt()` does the same for SAS transport files (.xpt), such as NHANES data files, and can read a zipped file (.zip) directly.

Use of AI. Parts of cdcanthro, including all the code for `fread_sas()` and `fread_xpt()`, 
were written with Claude (Opus 5.5), an AI model from Anthropic. David Freedman 
reviewed the changes and is responsible for the package. Results are tested 
against the CDC SAS program, the WHO anthro package and haven; `fread_sas` was 
tested on numerous sas7bdat datasets. Claude was also used to improve the 
performance of `cdc_z()` and `who_z()`.

## Installation

From CRAN:

```r
install.packages("cdcanthro")
```

Development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("CDC-DNPAO/cdcanthro")
```

The vignette is not installed this way; to include it, add
`build_vignettes = TRUE, dependencies = TRUE` to `install_github()` (this also
requires pandoc, which comes with RStudio).

Multi-threading works without any setup on Windows and Linux, and on macOS with
R 4.3 or later and packages from CRAN; see [Multi-threading](#multi-threading)
for details.

## Usage

For `cdc_z()` and `who_z()`, the inputs are a `data.frame`, `data.table` or tibble with a column named
`sex` (coded 1/2, M/F, boy/girl, male/female -- case-insensitive; other
numeric codings via `sex_code`) and whatever measurements are available.
Column names can be given quoted or unquoted. The same class of object is
returned, with the new columns added.

```r
library(cdcanthro)
library(data.table)

# CDC charts, ages 24 to < 240 months. NHanes is an example dataset in
# the package; its ages are completed months, so 0.5 is added (with a
# warning) to place each child at the midpoint of the month.
d <- copy(NHanes) # a data.table
out <- cdc_z(d, age = agemos, wt = wt, ht = ht, bmi = bmi)
out[, .(seqn, sex, agemos, waz, haz, bmiz, bmip, bmip95)]

# WHO standards, ages 0 to 1826 days. lenhei is recumbent length through
# 730 days and standing height after that.
d[, lenhei := fifelse(agedays <= 730, length, ht)]
young <- who_z(d[agedays <= 1826], agedays = agedays, wt = wt,
               lenhei = lenhei, headc = headc)
young[, .(seqn, agedays, who_waz, who_lhaz, who_bmiz, who_wflz, fwaz)]

# Gradual WHO-to-CDC transition for 2- to 5-year-olds. After running both who_z() and
# cdc_z(), the default column names
# line up and no arguments other than the data are needed.
both <- cdc_z(young, age = agemos, wt = wt, ht = ht)
gradual_z(both)[, .(agedays, who_waz, waz, grad_waz)]
```

Notes:

* Weight in kg, height/length in cm, BMI in kg/m^2, CDC age in months,
  WHO age in days.
* Children outside a reference's age range are kept in the output with
  `NA` for the computed metrics.
* `cdc_z()`'s `bmiz` and `bmip` use the extended values above the 95th
  percentile; the LMS-only values for children with obesity are returned as 
  `orig_bmiz` and `orig_bmip`.

See `?cdc_z`, `?who_z` and `?gradual_z` for the full list of output
variables and the formulas used, and [NEWS.md](NEWS.md) for changes by
version.

## Conventions

**Age units.** Each function takes age in the unit its reference tables use:

| Function      | Age argument | Unit   | Range with results        |
|---------------|--------------|--------|---------------------------|
| `cdc_z()`     | `age`        | months | 24.0 to < 240             |
| `who_z()`     | `agedays`    | days   | 0 to 1826                 |
| `gradual_z()` | `agedays`    | days   | 730 to 1826               |

Give age as precisely as you have it. If ages are *completed* months
(integers, as NHANES releases them), add 0.5 so that 36.5 would indicate the midpoint
of month 36; `cdc_z()` does this itself, with a warning, when every age is
a whole number. To convert days to months divide by 30.4375; to convert
completed months to days, add 0.5, multiply by 30.4375 and round.

**Output names.** CDC z-scores for weight, height and BMI have bare names (`waz`, `haz`, `bmiz`,
`bmip`, ...); WHO z-scores are prefixed `who_` (`who_waz`, `who_lhaz`,
...); WHO plausibility flags are prefixed `f` (`fwaz`, `flhaz`, ...);
gradual z-scores are prefixed `grad_` (`grad_waz`, ...). In `cdc_z()`
output, `bmiz`/`bmip` include the extended values above the 95th percentile
and `orig_bmiz`/`orig_bmip` are the LMS-only values. Because the three
sets of names never collide, `who_z()` and `cdc_z()` can be run on the
same data and `gradual_z(data)` then needs no other arguments -- its
defaults are exactly their output names.

**Two deliberate departures from a plain LMS calculation.** For BMI at or
above the CDC 95th percentile, `cdc_z()` returns the extended z-score and
percentile of Wei et al. (2020), which models BMI
above the 95th percentile as half-normal distribution. 
For the weight-based WHO indicators (`who_waz`, `who_wflz`, `who_bmiz`), `who_z()`
extrapolates the SD2 vs SD3 distance to values beyond +/-3 SD, as
does the WHO `anthro` package.

**Validation.** `cdc_z()` is checked against output of the CDC SAS program
on a sample of children's measurements (`tests/testthat/fixtures/sas_cdc.csv`). 
`who_z()` is similarly checked against output from the `anthro` package on CRAN;
`anthro` output is rounded to 2 decimal places.


## References

* CDC SAS program for the growth charts:
  https://www.cdc.gov/growth-chart-training/hcp/computer-programs/sas.html
* Daymont C, Hwang W, Paul IM, Shur N, Freedman DS. Creation and
  evaluation of new growth charts with a gradual transition from WHO to CDC
  values. *Pediatrics* 2025;156(3):e2025070697. doi:10.1542/peds.2025-070697
* Freedman DS, Woo JG, Ogden CL, Xu JH, Cole TJ. Distance and percent
  distance from median BMI as alternatives to BMI z-score. *Br J Nutr*
  2020;124(5):493-500. doi:10.1017/S0007114519002046
* Hales CM, Freedman DS, Akinbami L, Wei R, Ogden CL (2022).
  Evaluation of alternative body mass index (BMI) metrics to monitor weight
  status in children and adolescents with extremely high BMI using CDC
  BMI-for-age growth charts. *Vital and Health Statistics, Series 2*,
  No. 197, 1-42. doi:10.15620/cdc:121711.
* Kuczmarski RJ, Ogden CL, Guo SS, et al. 2000 CDC Growth Charts for the
  United States: methods and development. *Vital Health Stat* 2002;11(246):1-190.
* Wei R, Ogden CL, Parsons VL, Freedman DS, Hales CM. A method for
  calculating BMI z-scores and percentiles above the 95th percentile of the
  CDC growth charts. *Ann Hum Biol* 2020;47(6):514-521.
  doi:10.1080/03014460.2020.1808065
* World Health Organization, Department of Nutrition for Health and Development.
  WHO Child Growth Standards: Length/height-for-age, weight-for-age,
  weight-for-length, weight-for-height, and body mass index-for-age. Methods and
  Development. Geneva; 2006, https://www.who.int/publications/i/item/924154693X



## Citation

```r
citation("cdcanthro")
```

## Multi-threading

`cdc_z()` and `who_z()` compute z-scores, and `cdc_z()` also computes
percentiles, with compiled routines that run in parallel with OpenMP.
`fread_sas()` and `fread_xpt()` use several threads to read the file and to decode numeric
variables and factors. Results are identical for any number of threads; only
speed differs. For `cdc_z()` with a 27-million-row dataset on an M6 Mac mini,
multi-threading saves about 0.5 seconds.

The number of threads follows `data.table::getDTthreads()` and can be changed
with `data.table::setDTthreads()`.

When cdcanthro is installed, a `configure` script tests whether OpenMP works
and turns it on if it does:

- **Windows and Linux:** OpenMP is used automatically.
- **macOS:** the CRAN binary uses OpenMP, linking to the OpenMP runtime
  (`libomp.dylib`) that is included in R for macOS from CRAN (version 4.3.0 or
  later). Installing from source also uses OpenMP; it needs only Apple's
  command-line tools (`xcode-select --install`), not Homebrew.

cdcanthro runs single-threaded on a Mac in these cases:

- R that is not CRAN's build, for example R installed with Homebrew or conda.
- Binaries from repositories other than CRAN, such as Posit Package Manager.
  To get CRAN's binary, install with
  `install.packages("cdcanthro", repos = "https://cloud.r-project.org")`.
- R older than 4.3.0.

To check whether your installed copy uses OpenMP, run this in Terminal. It
prints `___kmpc_fork_call` on a Mac (or names beginning with `GOMP_` on Linux)
if OpenMP is in use, and nothing otherwise:

```sh
nm -u "$(Rscript -e 'cat(system.file("libs", "cdcanthro.so", package = "cdcanthro"))')" | grep -E "kmpc_fork_call|GOMP_parallel"
```

## Bug reports

Please use the [issue tracker](https://github.com/CDC-DNPAO/cdcanthro/issues).
