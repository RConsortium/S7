This patch fixes the factor conversion test that failed on R-devel and in the additional M1 Mac check for S7 1.0.0. The test now uses an integer factor code.

## R CMD check results

On macOS arm64 with R 4.6.1, `R CMD check --as-cran` reported 0 errors, 0 warnings, and 1 NOTE. The GitHub Actions package checks passed on Windows and macOS with R-release, and on Linux with R-devel, R-release, and the four previous R releases.

Win-builder reported 0 errors, 0 warnings, and 2 NOTEs on both R-release (4.6.2) and R-devel (r90926). Both builds reported the same compiled-code NOTE as macOS. The additional NOTE flagged the maintainer email override used to receive the Win-builder reports. The release uses the same maintainer address as S7 1.0.0.

The `Rf_findVarInFrame` issue is still pending resolution upstream. In the interim, CRAN has agreed to allow its continued use until a satisfactory alternative is available.

## revdepcheck results

We compared S7 1.0.1 with 1.0.0 across 141 CRAN reverse dependencies and found no new check problems.

We checked two Bioconductor packages separately on macOS. With both S7 versions, plyxp 1.6.1 passed and anansi 1.2.0 failed to install because a class union was not registered with S4.
