# cdcanthro: standardized growth metrics from the CDC and WHO growth charts

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/cdcanthro)](https://CRAN.R-project.org/package=cdcanthro)
[![License: GPL-3](https://img.shields.io/badge/license-GPL--3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
<!-- badges: end -->

`cdcanthro` calculates sex- and age-standardized z-scores, percentiles and
related metrics for weight, height (or length), BMI and head circumference
in children, using the LMS (lambda-mu-sigma) method and the reference
tables of the CDC Growth Charts and the WHO Child Growth Standards.

Three functions:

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
Mac users: the CRAN binary for macOS runs single-threaded. See
[Multithreading](#multithreading) to enable multithreading
by installing from source.

## Usage

The input is a `data.frame`, `data.table` or tibble with a column named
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
(integers, as NHANES releases them), add 0.5 so that 36 means the midpoint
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
on a sample of children's measurements (`tests/testthat/fixtures/sas_cdc.csv`),
with agreement to 1e-6 for every metric the SAS program produces. 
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

## Multithreading

Starting with version 0.7.0, `cdc_z()` computes percentiles with a small
compiled routine that runs in parallel with OpenMP when the package was built
with OpenMP support. Results are identical for any number of threads; only
speed differs.

- **Windows and Linux:** OpenMP is enabled automatically. No action is needed.
- **macOS:** the CRAN binary is built without OpenMP and runs single-threaded.
  To enable multithreading, install from source as described below.

With a 27-million-row dataset on an M6 Mac mini, multithreading saves about
0.5 seconds.

The number of threads follows `data.table::getDTthreads()` and can be changed
with `data.table::setDTthreads()`.

### Enabling OpenMP on macOS

Apple's compiler can build OpenMP code but does not include the OpenMP header
file, `omp.h`. The steps below get the header from
[Homebrew](https://brew.sh)'s `libomp` and link to the OpenMP runtime library,
`libomp.dylib`, that is already included in R for macOS from CRAN (version
4.3.0 or later). These directions are for Macs with Apple Silicon (M-series)
processors. The following works on my M6 Mac mini:

1. Install Apple's command-line tools, if they are not already installed:

   ```sh
   xcode-select --install
   ```

2. Install `libomp` with Homebrew:

   ```sh
   brew install libomp
   ```

3. Add these two lines to `~/.R/Makevars`, creating the file if it does not
   exist:

   ```make
   CPPFLAGS += -Xclang -fopenmp -I/opt/homebrew/opt/libomp/include
   LDFLAGS  += -L/Library/Frameworks/R.framework/Resources/lib -lomp
   ```

   The first line turns on OpenMP in Apple's compiler and points it to
   Homebrew's `omp.h`. The second links to the copy of `libomp.dylib` inside R,
   so every package uses the same OpenMP runtime as R; this path follows R
   upgrades. To add the lines from Terminal:

   ```sh
   mkdir -p ~/.R
   cat >> ~/.R/Makevars <<'EOF'
   CPPFLAGS += -Xclang -fopenmp -I/opt/homebrew/opt/libomp/include
   LDFLAGS  += -L/Library/Frameworks/R.framework/Resources/lib -lomp
   EOF
   ```

4. Install cdcanthro from source:

   ```r
   install.packages("cdcanthro", type = "source")
   ```

To confirm that the installed copy is multithreaded, run this in Terminal. It
should print `___kmpc_fork_call`:

```sh
nm -u "$(Rscript -e 'cat(system.file("libs", "cdcanthro.so", package = "cdcanthro"))')" | grep kmpc_fork_call
```

Notes:

- An AI agent, such as Claude, can help with setting up OpenMP on a Mac.
- `~/.R/Makevars` applies to every package you build from source. With these
  settings, other packages that use OpenMP, such as data.table or fst, can
  also build with OpenMP when installed from source. CRAN binaries are not
  affected. To undo the change, delete the two lines.
- Installing the CRAN binary again, for example through `update.packages()`,
  makes cdcanthro single-threaded again. Reinstall it from source afterward.
- `brew upgrade` also updates `libomp`. If a source install fails after you
  upgrade Homebrew, R, or Xcode, check these settings first.

## Bug reports

Please use the [issue tracker](https://github.com/CDC-DNPAO/cdcanthro/issues).
