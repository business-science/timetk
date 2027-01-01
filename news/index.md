# Changelog

## timetk 2.9.2

#### CRAN compatibility

- Fixed
  [`tk_augment_slidify()`](https://business-science.github.io/timetk/reference/tk_augment_slidify.md)
  for purrr 1.3.0, which removed
  [`cross_df()`](https://purrr.tidyverse.org/reference/cross.html).
  Rolling columns keep their original order when multiple periods are
  requested
  ([\#174](https://github.com/business-science/timetk/issues/174),
  [\#176](https://github.com/business-science/timetk/issues/176)).

#### Bug fixes and maintenance

- [`anomalize()`](https://business-science.github.io/timetk/reference/anomalize.md)
  now enforces `.max_anomalies` per series. Only the highest scoring
  candidates up to the cap are flagged and cleaned
  ([\#171](https://github.com/business-science/timetk/issues/171),
  [\#180](https://github.com/business-science/timetk/issues/180)).
- Fourier terms are numeric for zoo monthly and quarterly indexes and
  remain finite beyond the 32-bit epoch range
  ([\#159](https://github.com/business-science/timetk/issues/159),
  [\#183](https://github.com/business-science/timetk/issues/183),
  [\#149](https://github.com/business-science/timetk/issues/149),
  [\#189](https://github.com/business-science/timetk/issues/189)).
- [`future_frame()`](https://business-science.github.io/timetk/reference/future_frame.md)
  handles single-observation groups, including character horizons. See
  [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md)
  for default intervals
  ([\#108](https://github.com/business-science/timetk/issues/108),
  [\#142](https://github.com/business-science/timetk/issues/142)).
- Categorical lags and leads preserve their type in short groups
  ([\#126](https://github.com/business-science/timetk/issues/126),
  [\#179](https://github.com/business-science/timetk/issues/179)).
- Calendar signatures respect the index time zone for week of month.
  Index conversions avoid conflicting time zone warnings
  ([\#147](https://github.com/business-science/timetk/issues/147),
  [\#156](https://github.com/business-science/timetk/issues/156)).
- Time series smooths and anomaly plots use current ggplot2 aesthetics
  ([\#169](https://github.com/business-science/timetk/issues/169),
  [\#173](https://github.com/business-science/timetk/issues/173),
  [\#175](https://github.com/business-science/timetk/issues/175),
  [\#185](https://github.com/business-science/timetk/issues/185),
  [\#172](https://github.com/business-science/timetk/issues/172),
  [\#181](https://github.com/business-science/timetk/issues/181)).
- Documented invalid month-end subtraction
  ([\#130](https://github.com/business-science/timetk/issues/130)) and
  removed partial argument matches in tests and anomaly calculations
  ([\#165](https://github.com/business-science/timetk/issues/165),
  [\#166](https://github.com/business-science/timetk/issues/166)).

## timetk 2.9.0

CRAN release: 2023-10-31

#### Anomalize Integration:

`anomalize` R package is now available in `timetk`:

1.  `anomlize()`: 1 function that breaks down, identifies, and cleans
    anomalies
2.  [`plot_anomalies()`](https://business-science.github.io/timetk/reference/plot_anomalies.md):
    Visualize the anomalies and anomaly bands
3.  [`plot_anomalies_decomp()`](https://business-science.github.io/timetk/reference/plot_anomalies.md):
    Visualize the time series decomposition. Make adjustments as needed.
4.  [`plot_anomalies_cleaned()`](https://business-science.github.io/timetk/reference/plot_anomalies.md):
    Visualize the before/after of cleaning anomalies.

Note - `anomalize(.method)`: Only the `.method = "stl"` is supported at
this time. The `"twitter"` method is also planned.

#### Other Changes:

- Removed dependency on tidymodels.
  ([\#154](https://github.com/business-science/timetk/issues/154),
  [@olivroy](https://github.com/olivroy)).

## timetk 2.8.4

CRAN release: 2023-09-22

Update forecasting vignette: Use `glmnet` for time series forecasting.

CRAN Fixes: - `tzdata` time zone fixes: - GB -\> Europe/London - NZ -\>
Pacific/Auckland  
- US/Eastern -\> America/New_York  
- US/Pacific -\> America/Los_Angeles - Add `@aliases` to timetk-package

## timetk 2.8.3

CRAN release: 2023-03-30

- remove support for `robets`
- remove `tidyquant` from examples
- remove `tidyverse` from examples
- add `FANG` dataset to `timetk` (port from `tidyquant`)
- cran: fix return, dontrun -\> donttest, options(max.print)

## timetk 2.8.2

CRAN release: 2022-11-17

**New Features**

- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md):
  Gets new arguments to specify `.x_intercept` and `.x_intercept_color`.
  [\#131](https://github.com/business-science/timetk/issues/131)

**Fixes**

- Fix error in
  [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md)
  when `.group_names` is not found.
  [\#121](https://github.com/business-science/timetk/issues/121)
- Merge variable checking update needed for `recipes >= 1.0.3`
  [\#132](https://github.com/business-science/timetk/issues/132)

## timetk 2.8.1

CRAN release: 2022-05-31

#### Trelliscope Plotting

- Expose the `facet_trelliscope()` plotting parameters.
  - [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md)
  - [`plot_time_series_boxplot()`](https://business-science.github.io/timetk/reference/plot_time_series_boxplot.md)
  - [`plot_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/plot_anomaly_diagnostics.md)

## timetk 2.8.0

CRAN release: 2022-04-07

**New Features**

Many of the plotting functions have been upgraded for use with
`trelliscopejs` for easier visualization of many time series.

- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md):
  - Gets a new argument `trelliscope`: Used for visualizing many time
    series.
  - Gets a new argument `.facet_strip_remove` to remove facet strips
    since trelliscope is automatically labeled.
  - Gets a new argument `.facet_nrow` to adjust grid with trelliscope.
  - The default argument for `facet_collapse = TRUE` was changed to
    `FALSE` for better compatibility with Trelliscope JS. This may cause
    some plots to have multiple groups take up extra space in the strip.
- [`plot_time_series_boxplot()`](https://business-science.github.io/timetk/reference/plot_time_series_boxplot.md):
  - Gets a new argument `trelliscope`: Used for visualizing many time
    series.
  - Gets a new argument `.facet_strip_remove` to remove facet strips
    since trelliscope is automatically labeled.
  - Gets a new argument `.facet_nrow` to adjust grid with trelliscope.
  - The default argument for `.facet_collapse = TRUE` was changed to
    `FALSE` for better compatibility with Trelliscope JS. This may cause
    some plots to have multiple groups take up extra space in the strip.
- [`plot_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/plot_anomaly_diagnostics.md):
  - Gets a new argument `trelliscope`: Used for visualizing many time
    series.
  - Gets a new argument `.facet_strip_remove` to remove facet strips
    since trelliscope is automatically labeled.
  - Gets a new argument `.facet_nrow` to adjust grid with trelliscope.
  - The default argument for `.facet_collapse = TRUE` was changed to
    `FALSE` for better compatibility with Trelliscope JS. This may cause
    some plots to have multiple groups take up extra space in the strip.

**Updates & Bug Fixes**

- Recipes steps
  (e.g. [`step_timeseries_signature()`](https://business-science.github.io/timetk/reference/step_timeseries_signature.md))
  use the new
  [`recipes::print_step()`](https://recipes.tidymodels.org/reference/recipes-internal.html)
  function. Requires `recipes >= 0.2.0`.
  [\#110](https://github.com/business-science/timetk/issues/110)

- Offset parameter in
  [`step_log_interval()`](https://business-science.github.io/timetk/reference/step_log_interval.md)
  was not working properly. Now works.
  [\#103](https://github.com/business-science/timetk/issues/103)

**Potential Breaking Changes**

- The default argument for `.facet_collapse = TRUE` was changed to
  `FALSE` for better compatibility with Trelliscope JS. This may cause
  some plots to have multiple groups take up extra space in the strip.

## timetk 2.7.0

CRAN release: 2022-01-19

**New Features**

- [`tk_tsfeatures()`](https://business-science.github.io/timetk/reference/tk_tsfeatures.md):
  A new function that makes it easy to generate time series feature
  matrix using `tsfeatures`. The main benefit is that you can pipe time
  series data in `tibbles` with `dplyr` groups. The features will be
  produced by group.
  [\#95](https://github.com/business-science/timetk/issues/95)
  [\#84](https://github.com/business-science/timetk/issues/84)

- [`plot_time_series_boxplot()`](https://business-science.github.io/timetk/reference/plot_time_series_boxplot.md):
  A new function that makes plotting time series boxplots simple using a
  `.period` argument for time series aggregation.

**New Vignettes**

- [Time Series
  Clustering:](https://business-science.github.io/timetk/articles/TK09_Clustering.html)
  Uses the new
  [`tk_tsfeatures()`](https://business-science.github.io/timetk/reference/tk_tsfeatures.md)
  function to perform time series clustering.
  [\#95](https://github.com/business-science/timetk/issues/95)
  [\#84](https://github.com/business-science/timetk/issues/84)

- [Time Series
  Visualization:](https://business-science.github.io/timetk/articles/TK04_Plotting_Time_Series.html)
  Updated to include
  [`plot_time_series_boxplot()`](https://business-science.github.io/timetk/reference/plot_time_series_boxplot.md)
  and
  [`plot_time_series_regression()`](https://business-science.github.io/timetk/reference/plot_time_series_regression.md).

**Improvements**

Improvements for **point forecasting** when the target is n-periods into
the future.

- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md),
  [`time_series_split()`](https://business-science.github.io/timetk/reference/time_series_split.md):
  New parameter `point_forecast`. This is useful for testing / assessing
  the n-th prediction in the future. When set to `TRUE`, will return a
  single point that returns on the last value in `assess`.

**Fixes**

- Updates for rlang \> 0.4.11 (dev version)
  [\#98](https://github.com/business-science/timetk/issues/98)
- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md):
  Smoother no longer fails when time series has 1 observation
  [\#106](https://github.com/business-science/timetk/issues/106)

## timetk 2.6.2

CRAN release: 2021-11-16

**Improvements**

- [`summarize_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md):
  Added a `.week_start` argument to allow specifying `.week_start = 1`
  for Monday start. Default is 7 for Sunday Start. This can also be
  changed with the `lubridate` by setting the `lubridate.week.start`
  option.

- Plotting Functions:

  - Several plotting functions gain a new `.facet_dir` argument for
    adjusting the direction of `facet_wrap(dir)`.
    [\#94](https://github.com/business-science/timetk/issues/94)
  - Plot ACF Diagnostics
    ([`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md)):
    Change default parameter to `.show_white_noise_bars = TRUE`.
    [\#85](https://github.com/business-science/timetk/issues/85)
  - `plot_timeseries_regression()`: Can now `show_summary` for
    group-wise models when visualizing groups

- Time Series CV
  ([`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md)):
  Add Label for `tune_results`

- Improve speed of
  [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md).
  [\#93](https://github.com/business-science/timetk/issues/93)

**Bug Fixes**

- [`tk_make_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_timeseries.md)
  and
  [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md)
  are now able to handle end of months.
  [\#72](https://github.com/business-science/timetk/issues/72)

- `tk_tbl.zoo()`: Fix an issue when
  [`readr::type_convert()`](https://readr.tidyverse.org/reference/type_convert.html)
  produces warning messages about not having character columns in
  inputs. [\#89](https://github.com/business-science/timetk/issues/89)

- [`plot_time_series_regression()`](https://business-science.github.io/timetk/reference/plot_time_series_regression.md):
  Fixed an issue when lags are added to `.formula`. Pads lags with NA.

- [`step_fourier()`](https://business-science.github.io/timetk/reference/step_fourier.md)
  and
  [`fourier_vec()`](https://business-science.github.io/timetk/reference/fourier_vec.md):
  Fixed issue with step_fourier failing with one observation. Added
  scale_factor argument to override date sequences with the stored scale
  factor. [\#77](https://github.com/business-science/timetk/issues/77)

## timetk 2.6.1

CRAN release: 2021-01-18

**Improvements**

- [`tk_augment_slidify()`](https://business-science.github.io/timetk/reference/tk_augment_slidify.md),
  [`tk_augment_lags()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md),
  [`tk_augment_leads()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md),
  [`tk_augment_differences()`](https://business-science.github.io/timetk/reference/tk_augment_differences.md):
  Now works with multiple columns (passed via `.value`) and `tidyselect`
  (e.g. [`contains()`](https://tidyselect.r-lib.org/reference/starts_with.html)).

**Fixes**

- Reduce “New names” messages.

&nbsp;

    #> New names:
    #> * NA -> ...1 

- Remove dependency on `lazyeval`.
  [\#24](https://github.com/business-science/timetk/issues/24)
- Fix deprecated functions:
  [`select_()`](https://dplyr.tidyverse.org/reference/defunct-lazyeval.html)
  used with
  [`tk_xts_()`](https://business-science.github.io/timetk/reference/tk_xts.md).
  [\#52](https://github.com/business-science/timetk/issues/52)

## timetk 2.6.0

CRAN release: 2020-11-21

**New Functions**

- [`filter_period()`](https://business-science.github.io/timetk/reference/filter_period.md)
  ([\#64](https://github.com/business-science/timetk/issues/64)):
  Applies filtering expressions within time-based periods (windows).
- [`slice_period()`](https://business-science.github.io/timetk/reference/slice_period.md)
  ([\#64](https://github.com/business-science/timetk/issues/64)):
  Applies slices within time-based periods (windows).
- [`condense_period()`](https://business-science.github.io/timetk/reference/condense_period.md)
  ([\#64](https://github.com/business-science/timetk/issues/64)):
  Converts a periodicity from a higher (e.g. daily) to lower
  (e.g. monthly) frequency. Similar to
  [`xts::to.period()`](https://rdrr.io/pkg/xts/man/to.period.html) and
  `tibbletime::as_period()`.
- [`tk_augment_leads()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md)
  and
  [`lead_vec()`](https://business-science.github.io/timetk/reference/lag_vec.md)
  ([\#65](https://github.com/business-science/timetk/issues/65)): Added
  to make it easier / more obvious on how to create leads.

**Fixes**

- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md):
  Fix bug with Panel Data. Train/Test Splits only returning 1st
  observation in final time stamp. Should return all observations.
- [`future_frame()`](https://business-science.github.io/timetk/reference/future_frame.md)
  and
  [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md):
  Now sort the incoming index to ensure dates returned go into the
  future.
- [`tk_augment_lags()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md)
  and
  [`tk_augment_slidify()`](https://business-science.github.io/timetk/reference/tk_augment_slidify.md):
  Now overwrite column names to match the behavior of
  [`tk_augment_fourier()`](https://business-science.github.io/timetk/reference/tk_augment_fourier.md)
  and
  [`tk_augment_differences()`](https://business-science.github.io/timetk/reference/tk_augment_differences.md).

## timetk 2.5.0

CRAN release: 2020-10-22

**Improvements**

- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md):
  Now works with time series groups. This is great for working with
  panel data.
- [`future_frame()`](https://business-science.github.io/timetk/reference/future_frame.md):
  Gets a new argument called `.bind_data`. When set to `TRUE`, it
  performs a data binding operation with the incoming data and the
  future frame.

**Miscellaneous**

- Tune startup messages
  ([\#63](https://github.com/business-science/timetk/issues/63))

## timetk 2.4.0

CRAN release: 2020-10-08

- [`step_slidify_augment()`](https://business-science.github.io/timetk/reference/step_slidify_augment.md) -
  A variant of step slidify that adds multiple rolling columns inside of
  a recipe.

**Bug Fixes**

- Add warning when `%+time%` and `%-time%` return missing values
- Fix issues with
  [`tk_make_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_timeseries.md)
  and
  [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md)
  providing odd results for regular time series. [GitHub Issue
  60](https://github.com/business-science/timetk/issues/60)

## timetk 2.3.0

CRAN release: 2020-09-29

**New Functionality**

- [`tk_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/tk_time_series_cv_plan.md) -
  Now works with k-fold cross validation objects from
  [`vfold_cv()`](https://rsample.tidymodels.org/reference/vfold_cv.html)
  function.

- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md) -
  Added new argument `.fill_na_direction` to specify a
  [`tidyr::fill()`](https://tidyr.tidyverse.org/reference/fill.html)
  strategy for filling missing data.

**Bug Fixes**

- Augment functions
  (e.g. [`tk_augment_lags()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md)) -
  Fix bug with grouped functions not being exported
- Vectorized Functions - Compatabiliy with `ts` class

## timetk 2.2.1

CRAN release: 2020-09-01

**New Functions**

- `step_log_interval_vec()` - Extends the
  [`log_interval_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md)
  for `recipes` preprocessing.

**Parallel Processing**

- Parallel backend for use with `tune` and `recipes`

**Bug Fixes**

- [`log_interval_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md) -
  Correct the messaging
- `complement.ts_cv_split` - Helper to show time series cross validation
  splits in list explorer.

## timetk 2.2.0

CRAN release: 2020-07-18

**New Functions**

- [`mutate_by_time()`](https://business-science.github.io/timetk/reference/mutate_by_time.md):
  For applying mutates by time windows
- [`log_interval_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md)
  &
  [`log_interval_inv_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md):
  For constrained interval forecasting.

**Improvements**

- [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md):
  A new argument, `.show_white_noise_bars` for adding white noise bars
  to an ACF / PACF Plot.
- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md):
  New arguments `.start_date` and `.end_date` for expanding/contracting
  the padding windows.

## timetk 2.1.0

CRAN release: 2020-07-03

**New Functions**

- [`plot_time_series_regression()`](https://business-science.github.io/timetk/reference/plot_time_series_regression.md):
  Convenience function to visualize & explore features using Linear
  Regression ([`stats::lm()`](https://rdrr.io/r/stats/lm.html) formula).
- [`time_series_split()`](https://business-science.github.io/timetk/reference/time_series_split.md):
  A convenient way to return a single split from
  [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md).
  Returns the split in the same format as
  [`rsample::initial_time_split()`](https://rsample.tidymodels.org/reference/initial_split.html).

**Improvements**

- **Auto-detect date and date-time**: Affects
  [`summarise_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md),
  [`filter_by_time()`](https://business-science.github.io/timetk/reference/filter_by_time.md),
  `tk_summary_diagnostics`
- [`tk_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/tk_time_series_cv_plan.md):
  Allow a single resample from
  [`rsample::initial_time_split`](https://rsample.tidymodels.org/reference/initial_split.html)
  or
  [`timetk::time_series_split`](https://business-science.github.io/timetk/reference/time_series_split.md)
- **Updated Vignette:** The vignette, “Forecasting Using the Time Series
  Signature”, has been updated with `modeltime` and `tidymodels`.

**Plotting Improvements**

- **All plotting functions now support Tab Completion** (a minor
  breaking change was needed to do so, see breaking changes below)
- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md):
  - Add `.legend_show` to toggle on/off legends.
  - Permit numeric index (fix issue with smoother failing)

**Breaking Changes**

- **Tab Completion**: Replace `...` with `.facet_vars` or `.ccf_vars`.
  This change is needed to improve tab-completion. It affects :
  - [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md)
  - [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md)
  - [`plot_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/plot_anomaly_diagnostics.md)
  - [`plot_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/plot_seasonal_diagnostics.md)
  - [`plot_stl_diagnostics()`](https://business-science.github.io/timetk/reference/plot_stl_diagnostics.md)

**Bug Fixes**

- [`fourier_vec()`](https://business-science.github.io/timetk/reference/fourier_vec.md)
  and `step_fourier_vec()`: Add error if observations have zero
  difference.
  [Issue](https://github.com/business-science/timetk/issues/40)
  [\#40](https://github.com/business-science/timetk/issues/40).

## timetk 2.0.0

CRAN release: 2020-05-31

**New Interactive Plotting Functions**

- [`plot_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/plot_anomaly_diagnostics.md):
  Visualize Anomalies for One or More Time Series

**New Data Wrangling Functions**

- [`future_frame()`](https://business-science.github.io/timetk/reference/future_frame.md):
  Make a future tibble from an existing time-based tibble.

**New Diagnostic / Data Processing Functions**

- [`tk_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/tk_anomaly_diagnostics.md) -
  Group-wise anomaly detection and diagnostics. A wrapper for the
  `anomalize` R package functions without importing `anomalize`.

**New Vectorized Functions**:

- [`ts_clean_vec()`](https://business-science.github.io/timetk/reference/ts_clean_vec.md) -
  Replace Outliers & Missing Values in a Time Series
- [`standardize_vec()`](https://business-science.github.io/timetk/reference/standardize_vec.md) -
  Centers and scales a time series to mean 0, standard deviation 1
- [`normalize_vec()`](https://business-science.github.io/timetk/reference/normalize_vec.md) -
  Normalizes a time series to Range: (0, 1)

**New Recipes Preprocessing Steps**:

- [`step_ts_pad()`](https://business-science.github.io/timetk/reference/step_ts_pad.md) -
  Preprocessing for padding time series data. Adds rows to fill in gaps
  and can be used with
  [`step_ts_impute()`](https://business-science.github.io/timetk/reference/step_ts_impute.md)
  to interpolate going from low to high frequency!
- [`step_ts_clean()`](https://business-science.github.io/timetk/reference/step_ts_clean.md) -
  Preprocessing step for cleaning outliers and imputing missing values
  in a time series.

**New Parsing Functions**

- [`parse_date2()`](https://business-science.github.io/timetk/reference/parse_date2.md)
  and
  [`parse_datetime2()`](https://business-science.github.io/timetk/reference/parse_date2.md):
  These are similar to
  [`readr::parse_date()`](https://readr.tidyverse.org/reference/parse_datetime.html)
  and
  [`lubridate::as_date()`](https://lubridate.tidyverse.org/reference/as_date.html)
  in that they parse character vectors to date and datetimes. The key
  advantage is SPEED.
  [`parse_date2()`](https://business-science.github.io/timetk/reference/parse_date2.md)
  uses `anytime` package to process using C++ `Boost.Date_Time` library.

**Improvements**:

- [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md):
  The `.lags` argument now handles time-based phrases
  (e.g. `.lags = "1 month"`).
- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md):
  Implements time-based phrases (e.g. `initial = "5 years"` and
  `assess = "1 year"`)
- [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md):
  The `n_future` argument has been deprecated for a new `length_out`
  argument that accepts both numeric input (e.g. `length_out = 12`) and
  time-based phrases (e.g. `length_out = "12 months"`). A major
  improvement is that numeric values define the number of timestamps
  returned even if weekends are removed or holidays are removed. Thus,
  you can always anticipate the length.
  ([Issue](https://github.com/business-science/timetk/issues/19)
  [\#19](https://github.com/business-science/timetk/issues/19)).
- `diff_vec`: Now reports the initial values used in the differencing
  calculation.

**Bug Fixes**:

- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md):
  - Fix name collision when `.value = .value`.
- [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md):
  - Respect timezones
- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md):
  - Fix incorrect calculation of starts/stops
  - Make `skip = 1` default. `skip = 0` does not make sense.
  - Fix issue with `skip` adding 1 to stops.
  - Fix printing method
- [`plot_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.md)
  &
  [`tk_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/tk_time_series_cv_plan.md):
  - Prevent name collisions when underlying data has column “id” or
    “splits”
- [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md):
  - Fix bug when day of month doesn’t exist. Lubridate
    [`period()`](https://lubridate.tidyverse.org/reference/period.html)
    returns `NA`. Fix implemented with
    [`ceiling_date()`](https://lubridate.tidyverse.org/reference/round_date.html).
- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md):
  - Fix `pad_value` so only inserts pad values where new row was
    inserted.
- [`step_ts_clean()`](https://business-science.github.io/timetk/reference/step_ts_clean.md),
  [`step_ts_impute()`](https://business-science.github.io/timetk/reference/step_ts_impute.md):
  - Fix issue with `lambda = NULL`

**Breaking Changes**:

These should not be of major impact since the 1.0.0 version was just
released.

- Renamed `impute_ts_vec()` to
  [`ts_impute_vec()`](https://business-science.github.io/timetk/reference/ts_impute_vec.md)
  for consistency with
  [`ts_clean_vec()`](https://business-science.github.io/timetk/reference/ts_clean_vec.md)
- Renamed `step_impute_ts()` to
  [`step_ts_impute()`](https://business-science.github.io/timetk/reference/step_ts_impute.md)
  for consistency with underlying function
- Renamed `roll_apply_vec()` to
  [`slidify_vec()`](https://business-science.github.io/timetk/reference/slidify_vec.md)
  for consistency with
  [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
  & relationship to `slider` R package
- Renamed `step_roll_apply` to
  [`step_slidify()`](https://business-science.github.io/timetk/reference/step_slidify.md)
  for consistency with
  [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
  & relationship to `slider` R package
- Renamed `tk_augment_roll_apply` to
  [`tk_augment_slidify()`](https://business-science.github.io/timetk/reference/tk_augment_slidify.md)
  for consistency with
  [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
  & relationship to `slider` R package
- [`plot_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.md)
  and
  [`tk_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/tk_time_series_cv_plan.md):
  Changed argument from `.rset` to `.data`.

## timetk 1.0.0

CRAN release: 2020-04-19

**New Interactive Plotting Functions**:

- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md) -
  **A workhorse time-series plotting function** that generates
  interactive `plotly` plots, consolidates 20+ lines of `ggplot2` code,
  and scales well to many time series using dplyr groups.
- [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md) -
  Visualize the ACF, PACF, and any number of CCFs in one plot for
  Multiple Time Series. Interactive `plotly` by default.
- [`plot_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/plot_seasonal_diagnostics.md) -
  Visualize Multiple Seasonality Features for One or More Time Series.
  Interactive `plotly` by default.
- [`plot_stl_diagnostics()`](https://business-science.github.io/timetk/reference/plot_stl_diagnostics.md) -
  Visualize STL Decomposition Features for One or More Time Series.
- [`plot_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.md) -
  Visualize the Time Series Cross Validation plan made with
  [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md).

**New Time Series Data Wrangling**:

- [`summarise_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md) -
  A time-based variant of
  [`dplyr::summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
  for flexible summarization using common time-based criteria.
- [`filter_by_time()`](https://business-science.github.io/timetk/reference/filter_by_time.md) -
  A time-based variant of
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  for flexible filtering by time-ranges.
- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md) -
  Insert time series rows with regularly spaced timestamps.
- [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md) -
  Make any function a rolling / sliding function.
- [`between_time()`](https://business-science.github.io/timetk/reference/between_time.md) -
  A time-based variant of
  [`dplyr::between()`](https://dplyr.tidyverse.org/reference/between.html)
  for flexible time-range detection.
- [`add_time()`](https://business-science.github.io/timetk/reference/time_arithmetic.md) -
  Add for time series index. Shifts an index by a `period`.

**New Recipe Functions:**

Feature Generators:

- [`step_holiday_signature()`](https://business-science.github.io/timetk/reference/step_holiday_signature.md) -
  New recipe step for adding 130 holiday features based on individual
  holidays, locales, and stock exchanges / business holidays.
- [`step_fourier()`](https://business-science.github.io/timetk/reference/step_fourier.md) -
  New recipe step for adding fourier transforms for adding seasonal
  features to time series data
- `step_roll_apply()` - New recipe step for adding rolling summary
  functions. Similar to
  [`recipes::step_window()`](https://recipes.tidymodels.org/reference/step_window.html)
  but is more flexible by enabling application of any summary function.
- [`step_smooth()`](https://business-science.github.io/timetk/reference/step_smooth.md) -
  New recipe step for adding Local Polynomial Regression (LOESS) for
  smoothing noisy time series
- [`step_diff()`](https://business-science.github.io/timetk/reference/step_diff.md) -
  New recipe for adding multiple differenced columns. Similar to
  [`recipes::step_lag()`](https://recipes.tidymodels.org/reference/step_lag.html).
- [`step_box_cox()`](https://business-science.github.io/timetk/reference/step_box_cox.md) -
  New recipe for transforming predictors. Similar to
  [`step_BoxCox()`](https://recipes.tidymodels.org/reference/step_BoxCox.html)
  with improvements for forecasting including “guerrero” method for
  lambda selection and handling of negative data.
- `step_impute_ts()` - New recipe for imputing a time series.

**New Rsample Functions**

- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md) -
  Create `rsample` cross validation sets for time series. This function
  produces a sampling plan starting with the most recent time series
  observations, rolling backwards.

**New Vector Functions:**

These functions are useful on their own inside of
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) and
power many of the new plotting and recipes functions.

- `roll_apply_vec()` - Vectorized rolling apply function - wraps
  [`slider::slide_vec()`](https://slider.r-lib.org/reference/slide.html)
- [`smooth_vec()`](https://business-science.github.io/timetk/reference/smooth_vec.md) -
  Vectorized smoothing function - Applies Local Polynomial Regression
  (LOESS)
- [`diff_vec()`](https://business-science.github.io/timetk/reference/diff_vec.md)
  and
  [`diff_inv_vec()`](https://business-science.github.io/timetk/reference/diff_vec.md) -
  Vectorized differencing function. Pads `NA`’s by default (unlike
  `stats::diff`).
- [`lag_vec()`](https://business-science.github.io/timetk/reference/lag_vec.md) -
  Vectorized lag functions. Returns both lags and leads (negative lags)
  by adjusting the `.lag` argument.
- [`box_cox_vec()`](https://business-science.github.io/timetk/reference/box_cox_vec.md),
  [`box_cox_inv_vec()`](https://business-science.github.io/timetk/reference/box_cox_vec.md),
  &
  [`auto_lambda()`](https://business-science.github.io/timetk/reference/box_cox_vec.md) -
  Vectorized Box Cox transformation. Leverages
  [`forecast::BoxCox.lambda()`](https://pkg.robjhyndman.com/forecast/reference/BoxCox.lambda.html)
  for automatic lambda selection.
- [`fourier_vec()`](https://business-science.github.io/timetk/reference/fourier_vec.md) -
  Vectorized Fourier Series calculation.
- `impute_ts_vec()` - Vectorized imputation of missing values for time
  series. Leverages
  [`forecast::na.interp()`](https://pkg.robjhyndman.com/forecast/reference/na.interp.html).

**New Augment Functions**:

All of the functions are designed for scale. They respect
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).

- [`tk_augment_holiday_signature()`](https://business-science.github.io/timetk/reference/tk_augment_holiday.md) -
  Add holiday features to a `data.frame` using only a time-series index.
- `tk_augment_roll_apply()` - Add multiple columns of rolling window
  calculations to a `data.frame`.
- [`tk_augment_differences()`](https://business-science.github.io/timetk/reference/tk_augment_differences.md) -
  Add multiple columns of differences to a `data.frame`.
- [`tk_augment_lags()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md) -
  Add multiple columns of lags to a `data.frame`.
- [`tk_augment_fourier()`](https://business-science.github.io/timetk/reference/tk_augment_fourier.md) -
  Add multiple columns of fourier series to a `data.frame`.

**New Make Functions**:

Make date and date-time sequences between start and end dates.

- [`tk_make_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_timeseries.md) -
  Super flexible function for creating daily and sub-daily time series.
- [`tk_make_weekday_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md) -
  Weekday sequence that accounts for both **stripping weekends and
  holidays**
- [`tk_make_holiday_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md) -
  Makes a sequence of dates corresponding to business holidays in
  calendars from `timeDate` (common non-working days)
- [`tk_make_weekend_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md) -
  Weekday sequence of dates for Saturday and Sunday (common non-working
  days)

**New Get Functions**:

- [`tk_get_holiday_signature()`](https://business-science.github.io/timetk/reference/tk_get_holiday.md) -
  Get 100+ holiday features using only a time-series index.
- [`tk_get_frequency()`](https://business-science.github.io/timetk/reference/tk_get_frequency.md)
  and
  [`tk_get_trend()`](https://business-science.github.io/timetk/reference/tk_get_frequency.md) -
  Automatic frequency and trend calculation from a time series index.

**New Diagnostic / Data Processing Functions**

- [`tk_summary_diagnostics()`](https://business-science.github.io/timetk/reference/tk_summary_diagnostics.md) -
  Group-wise time series summary.
- [`tk_acf_diagnostics()`](https://business-science.github.io/timetk/reference/tk_acf_diagnostics.md) -
  The data preparation function for
  [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md)
- [`tk_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/tk_seasonal_diagnostics.md) -
  The data preparation function for
  [`plot_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/plot_seasonal_diagnostics.md)
- [`tk_stl_diagnostics()`](https://business-science.github.io/timetk/reference/tk_stl_diagnostics.md) -
  Group-wise STL Decomposition (Season, Trend, Remainder). Data prep for
  [`plot_stl_diagnostics()`](https://business-science.github.io/timetk/reference/plot_stl_diagnostics.md).
- `tk_time_series_cv_plan` - The data preparation function for
  [`plot_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.md)

**New Datasets**

- **M4 Competition** - Sample “economic” datasets from hourly, daily,
  weekly, monthly, quarterly, and yearly.
- **Walmart Recruiting Retail Sales Forecasting Competition** - Sample
  of 7 retail time series
- **Web Traffic Forecasting (Wikipedia) Competition** - Sample of 10
  website time series
- **Taylor’s Energy Demand** - Single time series with 30-minute
  interval of energy demand
- **UCI Bike Sharing Daily** - A time series consisting of Capital
  Bikesharing Transaction Counts and related time-based features.

**Improvements:** \*
[`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md) -
Now accepts `n_future` as a time-based phrase like “12 seconds” or “1
year”.

**Bug Fixes:**

- [Don’t set timezone on
  date](https://github.com/business-science/timetk/pull/32) -
  Accommodate recent changes to `lubridate::tz<-` which now returns
  POSIXct when used Date objects. Fixed in PR32 by
  [@vspinu](https://github.com/vspinu).

**Potential Breaking Changes:**

- [`tk_augment_timeseries_signature()`](https://business-science.github.io/timetk/reference/tk_augment_timeseries.md) -
  Changed from `data` to `.data` to prevent name collisions when piping.

## timetk 0.1.3

CRAN release: 2020-03-18

**New Features:**

- `recipes` Integration - Ability to apply ***time series feature
  engineering*** in the `tidymodels` machine learning workflow.
  - [`step_timeseries_signature()`](https://business-science.github.io/timetk/reference/step_timeseries_signature.md) -
    New
    [`step_timeseries_signature()`](https://business-science.github.io/timetk/reference/step_timeseries_signature.md)
    for adding date and date-time features.
- New Vignette - *“Time Series Machine Learning”* (previously
  forecasting using the time series signature)

**Bug Fixes:**

- [`xts::indexTZ`](https://rdrr.io/pkg/xts/man/tzone.html) is
  deprecated. Use `tzone` instead.
- Replace `arrange_` with `arrange`.
- Fix failing tests due to `tidyquant` 1.0.0 upagrade (single stocks now
  return an extra symbol column).

## timetk 0.1.2

CRAN release: 2019-09-25

- Compatability with `tidyquant` v0.5.7 - Removed dependency on
  `tidyverse`
- Dependency cleanup - removed devtools and other unncessary
  dependencies.

## timetk 0.1.1

CRAN release: 2018-05-14

- Added `timeSeries` to Suggests to satisfy a CRAN issue.

## timetk 0.1.0

CRAN release: 2017-07-25

- Renamed package `timetk`. Was formerly `timekit`.
- Improvements:
  - Fixed issue with back-ticked date columns
  - Update pkgdown
  - support for `robets`
