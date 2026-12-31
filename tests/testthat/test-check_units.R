# Tests for the unit-error warnings: check_units() (utils-anthro.R) and
# its calls in cdc_z() and who_z().
#
# The main functions can give other warnings in the same call (e.g. the
# +0.5 month note for integer ages), so these tests collect every warning
# and look for the one they care about, rather than using expect_warning(),
# which in the 3rd edition lets unmatched warnings escape.

# All warning messages raised while evaluating `expr`. Messages are
# suppressed. Assignments inside `expr`
# still happen in the caller's frame, e.g. warnings_from(out <- cdc_z(d)).
warnings_from <- function(expr) {
  msgs <- character()
  suppressMessages(withCallingHandlers(
    expr,
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ))
  msgs
}

expect_warns_with  <- function(msgs, pattern) expect_true(any(grepl(pattern, msgs)),
  label = paste0("a warning matching '", pattern, "' (got: ",
                 paste(msgs, collapse = " | "), ")"))
expect_no_warn_with <- function(msgs, pattern) expect_false(any(grepl(pattern, msgs)),
  label = paste0("no warning matching '", pattern, "' (got: ",
                 paste(msgs, collapse = " | "), ")"))

pat_years   <- "Is age in years"
pat_days    <- "Is age in days"
pat_months  <- "Is age in months"
pat_meters  <- "Is height in meters"


# ---- check_units(): unit = "months" (cdc_z) ---------------------------------

test_that("check_units: months, ages that look like years warn", {
  expect_warning(check_units(c(3.5, 10.2, 17.8), "months"), pat_years)
})

test_that("check_units: months, ages that look like days warn", {
  expect_warning(check_units(c(800, 2000, 5000), "months"), pat_days)
})

test_that("check_units: months, plausible ages give no warning", {
  expect_no_warning(check_units(c(30, 100, 200), "months", ht = c(95, 130, 165)))
  # max exactly 24 is not 'all < 24'; median exactly 240 is not '> 240'
  expect_no_warning(check_units(c(20, 24), "months"))
  expect_no_warning(check_units(c(200, 240, 300), "months"))
})

# ---- check_units(): unit = "days" (who_z) -----------------------------------

test_that("check_units: days, newborn sample (short lengths) gives no warning", {
  expect_no_warning(check_units(0:60, "days", ht = seq(50, 62, length.out = 61)))
})

test_that("check_units: days, months entered as days warn when length is long", {
  expect_warning(check_units(0:60, "days", ht = seq(50, 110, length.out = 61)),
                 pat_months)
})

test_that("check_units: days, no length data means no age warning", {
  expect_no_warning(check_units(0:60, "days"))
  expect_no_warning(check_units(0:60, "days", ht = rep(NA_real_, 61)))
})

test_that("check_units: days, boundaries are max age 72 and median length 65", {
  # warns at max age 72 ...
  expect_warning(check_units(c(10, 72), "days", ht = c(80, 90)), pat_months)
  # ... but not at 73
  expect_no_warning(check_units(c(10, 73), "days", ht = c(80, 90)))
  # median length exactly 65 is not '> 65'
  expect_no_warning(check_units(c(10, 60), "days", ht = c(64, 66)))
})

test_that("check_units: 65 cm threshold is above WHO +3 SD length at 72 days", {
  # The threshold is meant to sit above any real sample of infants aged 0-72
  # days. Recompute +3 SD length at 72 days from the reference table.
  r  <- who_age_rows(c(1, 2), c(72, 72))
  p3 <- bc_x(3, r$len_l, r$len_m, r$len_s)
  expect_true(all(p3 < 66))
  expect_true(max(p3) > 64)  # and not far above it, so the test stays sensitive
})

test_that("check_units: days, normal 0-5 y ages give no warning", {
  expect_no_warning(check_units(c(10, 900, 1800), "days", ht = c(55, 88, 110)))
})

# ---- check_units(): meters, NA and edge inputs -------------------------------

test_that("check_units: length/height in meters warns for either unit", {
  expect_warning(check_units(c(10, 900), "days", ht = c(0.55, 0.88)), pat_meters)
  expect_warning(check_units(c(60.5, 120.5), "months", ht = c(1.10, 1.38)), pat_meters)
})

test_that("check_units: all-NA or empty ages give no warning and no error", {
  expect_no_warning(check_units(c(NA, NA), "days", ht = c(80, 90)))
  expect_no_warning(check_units(c(NA_real_, NA_real_), "months"))
  expect_no_warning(check_units(numeric(0), "months"))
})

test_that("check_units: returns invisible NULL", {
  expect_invisible(check_units(c(30, 100), "months"))
  expect_null(check_units(c(30, 100), "months"))
})


# ---- through cdc_z() ----------------------------------------------------------

test_that("cdc_z warns when age looks like years, and results are NA", {
  d <- data.frame(sex = c(1, 2, 1), age = c(3.5, 10.25, 17.8),
                  wt = c(15, 32, 70), ht = c(100, 140, 178))
  msgs <- warnings_from(out <- cdc_z(d, age = age))
  expect_warns_with(msgs, pat_years)
  expect_true(all(is.na(out$waz)))
})

test_that("cdc_z warns when age looks like days", {
  # not named agedays, which would be read as days (see test-units_age.R)
  d <- data.frame(sex = 1, age_d = c(800.2, 2000.1, 5000.7), wt = 6, ht = 60)
  msgs <- warnings_from(cdc_z(d, age = age_d))
  expect_warns_with(msgs, pat_days)
})

test_that("cdc_z warns when height is in meters", {
  d <- data.frame(sex = 1, agemos = c(60.5, 120.5), wt = c(18, 32), ht = c(1.10, 1.38))
  msgs <- warnings_from(cdc_z(d))
  expect_warns_with(msgs, pat_meters)
})

test_that("cdc_z gives no unit warning for plausible data", {
  d <- data.frame(sex = c(1, 2), agemos = c(60.3, 150.7),
                  wt = c(18, 40), ht = c(110, 150))
  msgs <- warnings_from(cdc_z(d))
  expect_no_warn_with(msgs, paste(pat_years, pat_days, pat_meters, sep = "|"))
})

test_that("cdc_z: height check is skipped when there is no ht column", {
  d <- data.frame(sex = 1, agemos = c(60.3, 150.7), wt = c(18, 40))
  msgs <- warnings_from(cdc_z(d))
  expect_no_warn_with(msgs, pat_meters)
})


# ---- through who_z() ----------------------------------------------------------

test_that("who_z warns when ages in months are passed as agedays", {
  d <- data.frame(sex = 1, agemos = c(6, 12, 24, 48),
                  wt = c(8, 10, 12, 16), lenhei = c(67, 75, 86, 103))
  msgs <- warnings_from(who_z(d, agedays = agemos))
  expect_warns_with(msgs, pat_months)
})

test_that("who_z gives no age warning for a newborn sample", {
  d <- data.frame(sex = c(1, 2, 1, 2), agedays = c(0, 14, 30, 60),
                  wt = c(3.3, 3.8, 4.4, 5.4), lenhei = c(50, 52, 54.5, 58))
  msgs <- warnings_from(who_z(d))
  expect_no_warn_with(msgs, pat_months)
})

test_that("who_z warns when length/height is in meters", {
  d <- data.frame(sex = 1, agedays = c(100, 900), wt = c(6, 12),
                  lenhei = c(0.62, 0.88))
  msgs <- warnings_from(who_z(d))
  expect_warns_with(msgs, pat_meters)
})

test_that("who_z: non-positive lengths are excluded before the check", {
  # zeros become NA in `work`; the remaining lengths are newborn-sized
  d <- data.frame(sex = 1, agedays = c(10, 20, 30),
                  wt = c(3.5, 3.9, 4.3), lenhei = c(0, 51, 53))
  msgs <- warnings_from(who_z(d))
  expect_no_warn_with(msgs, paste(pat_months, pat_meters, sep = "|"))
})

test_that("who_z gives no unit warning for plausible 0-5 y data", {
  d <- data.frame(sex = c(1, 2, 1), agedays = c(100, 900, 1700),
                  wt = c(6, 12, 18), lenhei = c(62, 86, 108))
  msgs <- warnings_from(who_z(d))
  expect_no_warn_with(msgs, paste(pat_months, pat_meters, sep = "|"))
})

