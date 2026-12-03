This patch fixes the factor conversion test that failed on R-devel and in the additional M1 Mac check for S7 1.0.0. The test now uses an integer factor code.

## R CMD check results

On macOS arm64 with R 4.6.1, `R CMD check --as-cran` reported 0 errors, 0 warnings, and 1 NOTE.

The `Rf_findVarInFrame` issue is still pending resolution upstream. In the interim, CRAN has agreed to allow its continued use until a satisfactory alternative is available.

## revdepcheck results

Checks comparing S7 1.0.0 and 1.0.1 across 143 CRAN reverse dependencies are in progress.
