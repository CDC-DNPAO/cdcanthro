# A child aged 730 days (exactly 2.0 years) is 730 / 30.4375 = 23.984
# months, just under the 24-month lower limit of the CDC charts. cdc_z()
# includes this child so the WHO and CDC charts meet at exactly 2 years.

age730 <- 730 / 30.4375   # 23.98357...
age729 <- 729 / 30.4375   # 23.95072...

run_cdc <- function(d) cdc_z(d, age = agemos, wt = wt, ht = ht)

test_that("a child aged 730 days gets CDC z-scores; 729 days does not", {
  d <- data.frame(
    sex    = c(1, 2, 1, 2),
    agemos = c(age730, age730, age729, age729),
    wt     = c(12.5, 12.0, 12.5, 12.0),
    ht     = c(87.0, 86.0, 87.0, 86.0)
  )
  # No warning either: the check for ages entered in years or days must not
  # fire when a 730-day child gets results.
  expect_no_warning(out <- run_cdc(d))

  for (v in c("waz", "haz", "bmiz", "wap", "hap", "bmip")) {
    expect_false(anyNA(out[[v]][1:2]), info = paste(v, "at 730 days"))
    expect_true(all(is.na(out[[v]][3:4])), info = paste(v, "at 729 days"))
  }
})

test_that("the 730-day child's z-scores are within 0.01 of those at 24.0 months", {
  # The largest difference between 23.984 and 24.0 months in cdc_ref_data
  # is 0.006 (height, girls), whether the age is recoded to 24 or
  # interpolated at 23.984.
  d <- data.frame(
    sex    = c(1, 1, 2, 2),
    agemos = c(age730, 24, age730, 24),
    wt     = c(12.5, 12.5, 12.0, 12.0),
    ht     = c(87.0, 87.0, 86.0, 86.0)
  )
  out <- run_cdc(d)
  for (v in c("waz", "haz", "bmiz")) {
    expect_lt(abs(out[[v]][1] - out[[v]][2]), 0.01, label = paste(v, "boys"))
    expect_lt(abs(out[[v]][3] - out[[v]][4]), 0.01, label = paste(v, "girls"))
  }
})

test_that("including a 730-day child does not shift other children's ages", {
  # Every other age is a whole number. The 730-day child's fractional age
  # means the ages are not all integers, so the +0.5 month alignment must
  # NOT be applied, and the other children keep their own ages.
  d <- data.frame(
    sex    = c(1, 2, 1),
    agemos = c(age730, 36, 120),
    wt     = c(12.5, 14.0, 32.0),
    ht     = c(87.0, 95.0, 139.0)
  )
  expect_no_warning(out <- run_cdc(d))

  # Same two children alone, with a fractional age so no alignment happens
  # there either: their z-scores must be identical.
  ref <- run_cdc(data.frame(
    sex    = c(2, 1, 1),
    agemos = c(36, 120, 60.5),
    wt     = c(14.0, 32.0, 18.0),
    ht     = c(95.0, 139.0, 108.0)
  ))
  for (v in c("waz", "haz", "bmiz")) {
    expect_equal(out[[v]][2:3], ref[[v]][1:2], info = v)
  }
})

test_that("check_units() warns only when every age is below 730 days", {
  # 730 days = 23.9836 months gets CDC results, so it must not trigger the
  # "all CDC results are NA" warning; 23.98 months (729.9 days) still does.
  expect_no_warning(cdcanthro:::check_units(age730, "months"))
  expect_warning(cdcanthro:::check_units(23.98, "months"),
                 "All ages are < 24 months")
})
