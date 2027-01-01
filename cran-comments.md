## Update to timetk 2.9.2

This patch fixes the CRAN example failures caused by purrr 1.3.0 making
`cross_df()` defunct. `tk_augment_slidify()` now uses `tidyr::expand_grid()`.
A regression test covers rolling column order and custom names.

## Test environment

macOS arm64, R 4.5.2, purrr 1.3.0

## R CMD check --as-cran results

0 errors | 0 warnings | 0 notes
