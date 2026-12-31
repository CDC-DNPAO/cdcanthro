# Tests for cdc_z(units_age = "days"): ages are divided by 30.4375 inside the
# function, 0.5 months is never added, and the input ages are unchanged.

all_warnings <- function(expr) {
  msgs <- character()
  withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  msgs
}

d_days <- data.frame(
  sex     = c(1, 2, 1, 2, 1, 2, 1),
  agedays = c(729, 730, 1000, 3672, 7304, 7305, NA),   # 7305 days = 240 months
  wt      = c(12, 12, 14, 60, 75, 60, 20),
  ht      = c(87, 86, 93, 140, 177, 163, 110)
)

test_that("ages in days give the same results as ages converted to months", {
  d_mos <- transform(d_days, agemos = agedays / 30.4375)
  for (av in c(FALSE, TRUE)) {
    expect_no_warning(
      days <- cdc_z(d_days, agedays, wt, ht, all_vars = av, units_age = "days"))
    mos <- cdc_z(d_mos, agemos, wt, ht, all_vars = av)
    expect_identical(days, mos[names(days)])
  }
  expect_identical(days$agedays, d_days$agedays)
  # results only for 730 to < 7305 days
  expect_identical(is.na(days$waz), c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
})

test_that("integer and double days give identical results", {
  i <- transform(d_days, agedays = as.integer(agedays))
  v <- c("waz", "haz", "bmiz")
  expect_identical(cdc_z(i, agedays, wt, ht, units_age = "days")[v],
                   cdc_z(d_days, agedays, wt, ht, units_age = "days")[v])
})

test_that("0.5 months is not added when days are a whole number of months", {
  one <- data.frame(sex = 2, agedays = 1461, wt = 16, ht = 101)   # 48 months
  expect_no_warning(alone <- cdc_z(one, agedays, wt, ht, units_age = "days"))
  # the same child with one whose age is not a whole number of months
  two   <- rbind(one, transform(one, agedays = 1500))
  other <- cdc_z(two, agedays, wt, ht, units_age = "days")
  v <- c("waz", "haz", "bmiz")
  expect_identical(alone[v], other[1, v])
  # in months, a whole number still gets 0.5 added
  expect_warning(m <- cdc_z(data.frame(sex = 2, agemos = 48, wt = 16, ht = 101)),
                 "integers")
  expect_gt(abs(m$haz - alone$haz), 0.01)
})

test_that("the default age column is agedays when units_age = 'days'", {
  both <- transform(d_days, agemos = agedays / 30.4375)
  expect_identical(cdc_z(both, units_age = "days"),
                   cdc_z(both, age = agedays, units_age = "days"))
  expect_error(cdc_z(both[names(both) != "agedays"], units_age = "days"),
               "'agedays' not found")
})

test_that("months given as days warn, and results are NA", {
  d <- data.frame(sex = 1, agemos = c(36.2, 120.7), wt = c(14, 33), ht = c(95, 139))
  msgs <- all_warnings(out <- cdc_z(d, age = agemos, units_age = "days"))
  expect_true(any(grepl("Is age in months or years", msgs)))
  expect_true(all(is.na(out$waz)))
})

test_that("a mostly adult sample in days is not told its ages are in days", {
  d <- data.frame(sex = 1, agedays = c(5000, 12000, 15000), wt = 70, ht = 175)
  expect_no_warning(cdc_z(d, units_age = "days"))
})

test_that("units_age is checked, and months remain the default", {
  expect_error(cdc_z(d_days, agedays, wt, ht, units_age = "years"), "should be one of")
  expect_error(cdc_z(transform(d_days, agedays = "a"), agedays, wt, ht,
                     units_age = "days"), "age in days")
  d <- data.frame(sex = 1:2, agemos = c(60.3, 150.7), wt = c(18, 40), ht = c(110, 150))
  expect_identical(cdc_z(d), cdc_z(d, units_age = "months"))
})

test_that("a column named agedays is read as days when units_age is not given", {
  days <- cdc_z(d_days, agedays, wt, ht, units_age = "days")
  expect_message(o1 <- cdc_z(d_days, agedays, wt, ht), "taken to be in days")
  expect_message(o2 <- cdc_z(d_days, "agedays", "wt", "ht"), "taken to be in days")
  expect_identical(o1, days)
  expect_identical(o2, days)
  # no message when units_age is given, or for other column names
  expect_no_message(cdc_z(d_days, agedays, wt, ht, units_age = "days"))
  expect_no_message(cdc_z(data.frame(sex = 1, agemos = 60.3, wt = 18, ht = 110)))
})

test_that("units_age = 'months' overrides the name agedays, with a message", {
  d <- data.frame(sex = 1:2, agedays = c(60.3, 150.7), wt = c(18, 40), ht = c(110, 150))
  m <- cdc_z(setNames(d, c("sex", "agemos", "wt", "ht")))
  expect_message(o <- cdc_z(d, agedays, units_age = "months"),
                 "named 'agedays', but units_age = \"months\"")
  expect_identical(o$waz, m$waz)
})

test_that("agedays is used, with one message, if age is not given and there is no agemos", {
  days <- cdc_z(d_days, agedays, wt, ht, units_age = "days")
  msgs <- capture_messages(o <- cdc_z(d_days))
  expect_length(msgs, 1)
  expect_match(msgs, "no 'agemos' column, so 'agedays' is used")
  expect_identical(o, days)
  # agemos is used, silently, when both columns are present
  both <- transform(d_days, agemos = 60.3)
  expect_no_message(b <- cdc_z(both))
  expect_identical(b$waz, cdc_z(both, age = agemos)$waz)
  # units_age = "months" is followed, with one message about the contradiction
  m <- data.frame(sex = 1:2, agedays = c(60.3, 150.7), wt = c(18, 40), ht = c(110, 150))
  msgs <- capture_messages(o <- cdc_z(m, units_age = "months"))
  expect_length(msgs, 1)
  expect_match(msgs, "'agedays' is used, but units_age = \"months\"")
  expect_identical(o$waz, cdc_z(transform(m, agemos = agedays))$waz)
  # neither column present: the error names both, whatever units_age is
  none <- d_days[names(d_days) != "agedays"]
  expect_error(cdc_z(none), "neither 'agemos' nor 'agedays'")
  expect_error(cdc_z(none, units_age = "months"), "neither 'agemos' nor 'agedays'")
  expect_error(cdc_z(none, units_age = "days"), "neither 'agemos' nor 'agedays'")
})
