# SAS transport files for testing fread_xpt()

These files are used to test `fread_xpt()` (tests/testthat/test-fread_xpt.R).
They come from the test suite of the pandas Python library,
https://github.com/pandas-dev/pandas, directory `pandas/tests/io/sas/data`
(commit f6b3856, December 2026), and are redistributed under pandas' BSD
3-Clause License, reproduced in ../sas7bdat/README.md.

| File | What it tests |
|---|---|
| SSHSV1_A.xpt, .csv | NHANES 1999-2000: 1,426 rows, 2 numeric variables |
| paxraw_d_short.xpt, .csv | NHANES 2005-2006 activity monitor data: the first 100 rows, 9 numeric variables |
| dates.xpt | date and datetime formats, missing values, text |
| dates.zip | dates.xpt, zipped with zip 3.0, with a "__MACOSX/._dates.xpt" file such as macOS adds |
| DEMO_PUF.cpt | a PROC CPORT file, which must be refused with a clear message |

The CSV files are pandas' expected values. dates.zip was made for this package. Other transport files are made by
the tests themselves, byte by byte, with `make_xpt()` in test-fread_xpt.R.
