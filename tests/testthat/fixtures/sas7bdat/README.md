# SAS test files for fread_sas()

These files were made by SAS and are used to test `fread_sas()`
(tests/testthat/test-fread_sas7bdat.R). They come from the test suite of the
pandas Python library, https://github.com/pandas-dev/pandas, directory
`pandas/tests/io/sas/data` (commit d95fd92f, December 2026), and are
redistributed under pandas' BSD 3-Clause License, reproduced below.

| File | What it tests |
|---|---|
| test1.sas7bdat  | 32-bit, little-endian (Windows) |
| test7.sas7bdat  | 64-bit, little-endian |
| test10.sas7bdat | 32-bit, big-endian |
| test13.sas7bdat | 64-bit, big-endian, data rows on a mix page |
| test_sas7bdat_1.csv | expected values for test1, test7, test10 and test13 (the same data) |
| test2.sas7bdat  | the same data, 32-bit, little-endian, compressed with COMPRESS=CHAR (RLE) |
| test14.sas7bdat | the same data, 64-bit, big-endian, compressed with COMPRESS=BINARY (RDC) |
| airline.sas7bdat, airline.csv | a numeric variable stored in 4 bytes |
| cars.sas7bdat   | numeric variables stored in 3 and 4 bytes |
| datetime.sas7bdat, datetime.csv | date and datetime formats, including extreme dates |
| load_log.sas7bdat | 2,097 rows of which 9 are marked deleted |
| zero_rows.sas7bdat | variables but no rows |

names.sas7bdat is not from pandas: it was written with haven::write_sas()
(haven 2.5.4) for the tests of variable names that are not syntactic in R
(_TYPE_, _FREQ_, if, NA, TRUE, in, NA_real_, and If, which is left alone).

The CSV files are pandas' expected values. The YEAR values in airline.csv
carry small conversion errors (e.g. 1958.00097 for 1958), so the tests
compare YEAR with the rounded CSV values.

## pandas license

BSD 3-Clause License

Copyright (c) 2008-2011, AQR Capital Management, LLC, Lambda Foundry, Inc. and PyData Development Team
All rights reserved.

Copyright (c) 2011-2026, Open source contributors.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

* Redistributions of source code must retain the above copyright notice, this
  list of conditions and the following disclaimer.

* Redistributions in binary form must reproduce the above copyright notice,
  this list of conditions and the following disclaimer in the documentation
  and/or other materials provided with the distribution.

* Neither the name of the copyright holder nor the names of its
  contributors may be used to endorse or promote products derived from
  this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
