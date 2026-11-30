# Missing BMI is calculated from weight and length/height.
#
# In who_z() and cdc_z(), a supplied bmi value is used where present; where it
# is missing, BMI is calculated as wt / (lenhei/100)^2 (who_z) or
# wt / (ht/100)^2 (cdc_z) for rows with both measurements (data.table::fcoalesce).
# The caller's bmi column is returned unchanged.
#
# Expected values come from running the same rows with no bmi column, where
# every BMI is calculated, so no z-scores are hard-coded here.

drop_bmi <- function(d) d[, setdiff(names(d), "bmi"), drop = FALSE]

# ---- who_z() -----------------------------------------------------------------

# Row 1: BMI supplied, and different from wt/lenhei^2 (16.75), so we can tell
#        which one was used.
# Rows 2-3: BMI missing, wt and lenhei present -> calculated.
# Row 4: BMI missing and lenhei missing -> cannot be calculated.
who_d <- data.frame(
  sex     = c(1, 2, 1, 2),
  agedays = c(365, 400, 200, 600),
  wt      = c(9.6, 9.0, 7.5, 10.5),
  lenhei  = c(75.7, 74.0, 66.0, NA),
  bmi     = c(17.5, NA, NA, NA)
)

test_that("who_z(): missing BMI is calculated from wt and lenhei", {
  out <- who_z(who_d)
  ref <- who_z(drop_bmi(who_d))          # no bmi column: all calculated
  expect_equal(out$who_bmiz[2:3], ref$who_bmiz[2:3])
  expect_false(anyNA(out$who_bmiz[2:3]))
})

test_that("who_z(): a supplied BMI is used, not replaced", {
  out      <- who_z(who_d)
  supplied <- who_z(who_d[1, c("sex", "agedays", "bmi")])
  calc     <- who_z(drop_bmi(who_d)[1, ])
  expect_equal(out$who_bmiz[1], supplied$who_bmiz)
  expect_false(isTRUE(all.equal(out$who_bmiz[1], calc$who_bmiz)))
})

test_that("who_z(): BMI stays NA when wt or lenhei is missing", {
  out <- who_z(who_d)
  expect_true(is.na(out$who_bmiz[4]))
  expect_true(is.na(out$fbmiz[4]))
})

test_that("who_z(): the input bmi column is returned unchanged", {
  out <- who_z(who_d)
  expect_identical(out$bmi, who_d$bmi)
  expect_false("bmi0" %in% names(out))
})

test_that("who_z(): caller's data.table is not modified", {
  dt  <- data.table::as.data.table(who_d)
  dt0 <- data.table::copy(dt)
  who_z(dt)
  expect_identical(dt$bmi, dt0$bmi)
  expect_identical(names(dt), names(dt0))
})

test_that("who_z(): integer and all-NA logical bmi columns are accepted", {
  ref <- who_z(drop_bmi(who_d))

  d_int <- who_d
  d_int$bmi <- c(17L, NA, NA, NA)
  expect_no_error(out_int <- who_z(d_int))
  expect_equal(out_int$who_bmiz[2:3], ref$who_bmiz[2:3])

  d_lgl <- who_d
  d_lgl$bmi <- NA                         # logical, all NA
  expect_no_error(out_lgl <- who_z(d_lgl))
  expect_equal(out_lgl$who_bmiz[1:3], ref$who_bmiz[1:3])
})

# ---- cdc_z() -----------------------------------------------------------------

# Non-integer ages, so cdc_z() does not add 0.5 months (and warn).
# Row 1: BMI supplied (wt/ht^2 would be 15.29). Rows 2-3: calculated.
# Row 4: ht missing -> cannot be calculated.
cdc_d <- data.frame(
  sex    = c(1, 2, 1, 2),
  agemos = c(60.5, 100.25, 150.75, 200.5),
  wt     = c(18.5, 25.0, 40.0, 55.0),
  ht     = c(110.0, 128.0, 150.0, NA),
  bmi    = c(16.8, NA, NA, NA)
)

test_that("cdc_z(): missing BMI is calculated from wt and ht", {
  out <- cdc_z(cdc_d)
  ref <- cdc_z(drop_bmi(cdc_d))
  for (v in c("bmiz", "bmip", "orig_bmiz", "bmip95", "perc_median", "mod_bmiz"))
    expect_equal(out[[v]][2:3], ref[[v]][2:3], label = v)
  expect_false(anyNA(out$bmiz[2:3]))
})

test_that("cdc_z(): a supplied BMI is used, not replaced", {
  out      <- cdc_z(cdc_d)
  supplied <- cdc_z(cdc_d[1, c("sex", "agemos", "bmi")])
  calc     <- cdc_z(drop_bmi(cdc_d)[1, ])
  expect_equal(out$bmiz[1], supplied$bmiz)
  expect_false(isTRUE(all.equal(out$bmiz[1], calc$bmiz)))
})

test_that("cdc_z(): BMI stays NA when wt or ht is missing", {
  out <- cdc_z(cdc_d)
  expect_true(is.na(out$bmiz[4]))
  expect_true(is.na(out$bmip95[4]))
})

test_that("cdc_z(): the input bmi column is returned unchanged", {
  out <- cdc_z(cdc_d)
  expect_identical(out$bmi, cdc_d$bmi)
  expect_false("bmi0" %in% names(out))
})

test_that("cdc_z(): caller's data.table is not modified", {
  dt  <- data.table::as.data.table(cdc_d)
  dt0 <- data.table::copy(dt)
  cdc_z(dt)
  expect_identical(dt$bmi, dt0$bmi)
  expect_identical(names(dt), names(dt0))
})

test_that("cdc_z(): integer and all-NA logical bmi columns are accepted", {
  ref <- cdc_z(drop_bmi(cdc_d))

  d_int <- cdc_d
  d_int$bmi <- c(17L, NA, NA, NA)
  expect_no_error(out_int <- cdc_z(d_int))
  expect_equal(out_int$bmiz[2:3], ref$bmiz[2:3])

  d_lgl <- cdc_d
  d_lgl$bmi <- NA
  expect_no_error(out_lgl <- cdc_z(d_lgl))
  expect_equal(out_lgl$bmiz[1:3], ref$bmiz[1:3])
})
