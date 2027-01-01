## timetk 2.9.2

This update addresses the December 17 CRAN notice. The slidify examples
failed because purrr 1.3.0 made cross_df() defunct. tk_augment_slidify()
now uses tidyr::expand_grid(). Tests verify column order and custom names
across multiple input columns and rolling periods.

The update also fixes anomaly caps, Fourier features, single-observation
groups, categorical lags and leads, time zones and ggplot2 deprecations.

## Checks

R CMD check --as-cran --run-donttest on macOS arm64 with R 4.5.2 and
purrr 1.3.0 completed with 0 errors, 0 warnings and 0 notes.
All 469 test expectations passed.

GitHub Actions package checks passed on Linux (R-devel, release and
oldrel-1), Windows (release) and macOS (release).

## Reverse dependencies

Compared 2.9.1 and 2.9.2 for all 14 CRAN reverse imports and 5 reverse
suggests on macOS with purrr 1.3.0. No new check errors, warnings or notes.
The finnts failures involving cross_df() were resolved. RTL had the same
compiler warning and healthyR the same R version note with both versions.

Reverse checks omitted manuals and vignettes, allowed unavailable optional
packages and skipped examples for alphavantager, FFdownload, LLMAgentR
and PortalHacienda. modeltime, modeltime.ensemble and modeltime.resample
passed. An additional 149 modeltime expectations passed on both versions
with CRAN skips disabled for the selected tests.
