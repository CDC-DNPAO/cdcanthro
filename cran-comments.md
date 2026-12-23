## Update

This is an update from 0.7.0 to 0.7.5.

* cdc_z() now includes a child aged 730 days (2.0 years). With age in months
  = days / 30.4375, this child is 23.98 months old, just under the 24-month
  lower limit of the CDC charts, and previously got NA. The age is used as
  given (it is not changed to 24.0); the reference values are interpolated at
  23.98 months. 
* cdc_z() now uses the log form of the LMS z-score, log(X/M)/S, only when
  |L| < 1e-6 (previously |L| < 0.01, as in the CDC SAS program). This affects
  height z-scores only, within narrow age ranges where L is near 0.
* Documentation corrections and additions. 

## Test environments
* local macOS (Apple silicon), R 4.6.2
* win-builder (devtools::check_win_devel())
* macOS builder (devtools::check_mac_release())
* Intel-based macOS (rhub_check())

## R CMD check results
0 errors | 0 warnings | 1 notes
(win-builder notes that there is a configuration script; no notes in other environments)

## Reverse dependencies
essential8
