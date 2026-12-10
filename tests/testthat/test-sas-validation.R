# Agreement with the CDC SAS program.
#
# To use: save SAS output as tests/testthat/fixtures/sas_cdc.csv with the
# inputs (sex, agemos, wt, ht, bmi) and one column per SAS result, named
# sas_<cdc_z output name>, e.g. sas_waz, sas_haz, sas_bmiz, sas_bmip,
# sas_mod_bmiz, sas_bmip95. Only the sas_* columns present are compared.
#
# Ages: cdc_z() adds 0.5 when every age is a whole number. Use ages with
# decimals (or include at least one) so both programs see the same ages.
# Tolerance: set it to match the digits SAS wrote to the CSV.
#
# Height near L = 0: the CDC SAS program uses the log form log(X/M)/S when
# |L| < 0.01; cdc_z() uses it only when |L| < 1e-4. For 1e-4 <= |L| < 0.01
# the two formulas differ slightly, so haz and hap are compared with SAS only
# where both programs use the same formula. (Weight and BMI L are never
# near 0 in the CDC tables.)

# Height L at each row's (sex, age), interpolated as cdc_z() does.
height_L <- function(sex, age) {
  r <- as.data.frame(cdcanthro::cdc_ref_data)
  out <- rep(NA_real_, length(age))
  for (s in 1:2) {
    i <- which(sex == s)
    rs <- r[r$sexn == s, ]
    out[i] <- stats::approx(rs$age, rs$hl, xout = age[i])$y
  }
  out
}

test_that("cdc_z() agrees with the CDC SAS program", {
  f <- test_path("fixtures", "sas_cdc.csv")
  skip_if_not(file.exists(f), "fixtures/sas_cdc.csv not present")
  tol <- 1e-6

  sas <- utils::read.csv(f)
  out <- cdc_z(sas[c("sex", "agemos", "wt", "ht", "bmi")])
  vars <- sub("^sas_", "", grep("^sas_", names(sas), value = TRUE))
  expect_gt(length(vars), 0)

  # Rows where R and SAS use different height formulas
  hl <- height_L(sas$sex, sas$agemos)
  differ <- !is.na(hl) & abs(hl) >= 1e-4 & abs(hl) < 0.01

  for (v in vars) {
    r <- out[[v]]
    s <- sas[[paste0("sas_", v)]]
    expect_false(is.null(r), label = paste(v, "is not a cdc_z() output column"))
    expect_identical(is.na(r), is.na(s), label = paste("NA pattern of", v))
    keep <- if (v %in% c("haz", "hap")) !differ else rep(TRUE, length(r))
    expect_lt(max(abs(r[keep] - s[keep]), na.rm = TRUE), tol,
              label = paste("max |R - SAS| for", v))
  }
})
