## Update

This is an update from 0.7.0 to 0.8.0.

* cdc_z() has a new argument, units_age ("months", the default, or "days").
  It is the last argument, so existing calls are unaffected, except that an age
  column named agedays is now taken to be in days rather than months.
* cdc_z() now includes a child aged 730 days (2.0 years). With age in months
  = days / 30.4375, this child is 23.98 months old, just under the 24-month
  lower limit of the CDC charts, and previously got NA.
* cdc_z() now uses the log form of the LMS z-score, log(X/M)/S, only when
  |L| < 1e-6 (previously |L| < 0.01, as in the CDC SAS program). This affects
  height z-scores only, within narrow age ranges where L is near 0.
* z-scores in cdc_z() and who_z() are now computed in compiled code (results
  unchanged).
* gradual_z() now returns the WHO z-score at exactly 730 days when the CDC
  z-score is missing, as documented, and keeps a data.frame's row names.
* Documentation corrections and additions.

## Test environments
* local macOS (Apple silicon), R 4.6.2
* win-builder (devtools::check_win_devel())
* macOS builder (devtools::check_mac_release())
* Intel-based macOS (rhub_check())

## R CMD check results
0 errors | 0 warnings | 1 note
(win-builder notes that there is a configuration script; no notes in other environments)

## Reverse dependencies
essential8 (Suggests cdcanthro): its tests were run with cdcanthro 0.8.0, with
no failures.
