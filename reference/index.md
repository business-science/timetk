# Package index

## Plotting Time Series

**Detect relationships through visualizations**

### Time Series Plotting

- [`plot_time_series()`](https://business-science.github.io/timetk/reference/plot_time_series.md)
  : Interactive Plotting for One or More Time Series
- [`plot_time_series_boxplot()`](https://business-science.github.io/timetk/reference/plot_time_series_boxplot.md)
  : Interactive Time Series Box Plots
- [`plot_time_series_regression()`](https://business-science.github.io/timetk/reference/plot_time_series_regression.md)
  : Visualize a Time Series Linear Regression Formula

### Correlation, Seasonalilty, & Anomaly Plotting

- [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md)
  : Visualize the ACF, PACF, and CCFs for One or More Time Series
- [`plot_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/plot_anomaly_diagnostics.md)
  : Visualize Anomalies for One or More Time Series
- [`plot_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/plot_seasonal_diagnostics.md)
  : Visualize Multiple Seasonality Features for One or More Time Series
- [`plot_stl_diagnostics()`](https://business-science.github.io/timetk/reference/plot_stl_diagnostics.md)
  : Visualize STL Decomposition Features for One or More Time Series

## Time Series Data Wrangling Operations

**Extension for `dplyr` for time-series data manipulations**

### Data Frame Operations

- [`summarise_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md)
  [`summarize_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md)
  : Summarise (for Time Series Data)
- [`mutate_by_time()`](https://business-science.github.io/timetk/reference/mutate_by_time.md)
  : Mutate (for Time Series Data)
- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md)
  : Insert time series rows with regularly spaced timestamps
- [`filter_by_time()`](https://business-science.github.io/timetk/reference/filter_by_time.md)
  : Filter (for Time-Series Data)
- [`filter_period()`](https://business-science.github.io/timetk/reference/filter_period.md)
  : Apply filtering expressions inside periods (windows)
- [`slice_period()`](https://business-science.github.io/timetk/reference/slice_period.md)
  : Apply slice inside periods (windows)
- [`condense_period()`](https://business-science.github.io/timetk/reference/condense_period.md)
  : Convert the Period to a Lower Periodicity (e.g. Go from Daily to
  Monthly)
- [`future_frame()`](https://business-science.github.io/timetk/reference/future_frame.md)
  : Make future time series from existing

### Anomaly Detection

- [`anomalize()`](https://business-science.github.io/timetk/reference/anomalize.md)
  : Automatic group-wise Anomaly Detection
- [`plot_anomalies()`](https://business-science.github.io/timetk/reference/plot_anomalies.md)
  [`plot_anomalies_decomp()`](https://business-science.github.io/timetk/reference/plot_anomalies.md)
  [`plot_anomalies_cleaned()`](https://business-science.github.io/timetk/reference/plot_anomalies.md)
  : Visualize Anomalies for One or More Time Series

### Function Operations

- [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
  : Create a rolling (sliding) version of any function

### Vector Operations

- [`between_time()`](https://business-science.github.io/timetk/reference/between_time.md)
  : Between (For Time Series): Range detection for date or date-time
  sequences
- [`add_time()`](https://business-science.github.io/timetk/reference/time_arithmetic.md)
  [`subtract_time()`](https://business-science.github.io/timetk/reference/time_arithmetic.md)
  [`` `%+time%` ``](https://business-science.github.io/timetk/reference/time_arithmetic.md)
  [`` `%-time%` ``](https://business-science.github.io/timetk/reference/time_arithmetic.md)
  : Add / Subtract (For Time Series)

## Time Series Features

Tidy integration with `tsfeatures`

- [`tk_tsfeatures()`](https://business-science.github.io/timetk/reference/tk_tsfeatures.md)
  : Time series feature matrix (Tidy)

## Augment Operations (Quickly Add Many Features)

**Add multiple columns to the original data. Respects `dplyr` groups.**

- [`tk_augment_timeseries_signature()`](https://business-science.github.io/timetk/reference/tk_augment_timeseries.md)
  : Add many time series features to the data
- [`tk_augment_holiday_signature()`](https://business-science.github.io/timetk/reference/tk_augment_holiday.md)
  : Add many holiday features to the data
- [`tk_augment_slidify()`](https://business-science.github.io/timetk/reference/tk_augment_slidify.md)
  : Add many rolling window calculations to the data
- [`tk_augment_differences()`](https://business-science.github.io/timetk/reference/tk_augment_differences.md)
  : Add many differenced columns to the data
- [`tk_augment_lags()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md)
  [`tk_augment_leads()`](https://business-science.github.io/timetk/reference/tk_augment_lags.md)
  : Add many lags to the data
- [`tk_augment_fourier()`](https://business-science.github.io/timetk/reference/tk_augment_fourier.md)
  : Add many fourier series to the data

## Vectorized Transformations

**Use with `mutate` to apply vectorized transformations to time series
data**

- [`box_cox_vec()`](https://business-science.github.io/timetk/reference/box_cox_vec.md)
  [`box_cox_inv_vec()`](https://business-science.github.io/timetk/reference/box_cox_vec.md)
  [`auto_lambda()`](https://business-science.github.io/timetk/reference/box_cox_vec.md)
  : Box Cox Transformation
- [`diff_vec()`](https://business-science.github.io/timetk/reference/diff_vec.md)
  [`diff_inv_vec()`](https://business-science.github.io/timetk/reference/diff_vec.md)
  : Differencing Transformation
- [`lag_vec()`](https://business-science.github.io/timetk/reference/lag_vec.md)
  [`lead_vec()`](https://business-science.github.io/timetk/reference/lag_vec.md)
  : Lag Transformation
- [`standardize_vec()`](https://business-science.github.io/timetk/reference/standardize_vec.md)
  [`standardize_inv_vec()`](https://business-science.github.io/timetk/reference/standardize_vec.md)
  : Standardize to Mean 0, Standard Deviation 1 (Center & Scale)
- [`normalize_vec()`](https://business-science.github.io/timetk/reference/normalize_vec.md)
  [`normalize_inv_vec()`](https://business-science.github.io/timetk/reference/normalize_vec.md)
  : Normalize to Range (0, 1)
- [`fourier_vec()`](https://business-science.github.io/timetk/reference/fourier_vec.md)
  : Fourier Series
- [`log_interval_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md)
  [`log_interval_inv_vec()`](https://business-science.github.io/timetk/reference/log_interval_vec.md)
  : Log-Interval Transformation for Constrained Interval Forecasting
- [`slidify_vec()`](https://business-science.github.io/timetk/reference/slidify_vec.md)
  : Rolling Window Transformation
- [`smooth_vec()`](https://business-science.github.io/timetk/reference/smooth_vec.md)
  : Smoothing Transformation using Loess
- [`ts_clean_vec()`](https://business-science.github.io/timetk/reference/ts_clean_vec.md)
  : Replace Outliers & Missing Values in a Time Series
- [`ts_impute_vec()`](https://business-science.github.io/timetk/reference/ts_impute_vec.md)
  : Missing Value Imputation for Time Series

## Feature Engineering Operations (Recipe Steps)

**Preprocessing & feature engineering operations for use with `recipes`
and the `tidymodels` ecosystem**

### Engineered Features

- [`step_timeseries_signature()`](https://business-science.github.io/timetk/reference/step_timeseries_signature.md)
  [`tidy(`*`<step_timeseries_signature>`*`)`](https://business-science.github.io/timetk/reference/step_timeseries_signature.md)
  : Time Series Feature (Signature) Generator
- [`step_holiday_signature()`](https://business-science.github.io/timetk/reference/step_holiday_signature.md)
  [`tidy(`*`<step_holiday_signature>`*`)`](https://business-science.github.io/timetk/reference/step_holiday_signature.md)
  : Holiday Feature (Signature) Generator
- [`step_fourier()`](https://business-science.github.io/timetk/reference/step_fourier.md)
  [`tidy(`*`<step_fourier>`*`)`](https://business-science.github.io/timetk/reference/step_fourier.md)
  : Fourier Features for Modeling Seasonality

### Lags & Diffs

See
[`recipes::step_lag()`](https://recipes.tidymodels.org/reference/step_lag.html)
for lagged features.

- [`step_diff()`](https://business-science.github.io/timetk/reference/step_diff.md)
  [`tidy(`*`<step_diff>`*`)`](https://business-science.github.io/timetk/reference/step_diff.md)
  : Create a differenced predictor

### Smoothing & Rolling

- [`step_smooth()`](https://business-science.github.io/timetk/reference/step_smooth.md)
  [`tidy(`*`<step_smooth>`*`)`](https://business-science.github.io/timetk/reference/step_smooth.md)
  : Smoothing Transformation using Loess
- [`step_slidify()`](https://business-science.github.io/timetk/reference/step_slidify.md)
  [`tidy(`*`<step_slidify>`*`)`](https://business-science.github.io/timetk/reference/step_slidify.md)
  : Slidify Rolling Window Transformation
- [`step_slidify_augment()`](https://business-science.github.io/timetk/reference/step_slidify_augment.md)
  [`tidy(`*`<step_slidify_augment>`*`)`](https://business-science.github.io/timetk/reference/step_slidify_augment.md)
  : Slidify Rolling Window Transformation (Augmented Version)

### Variance Reduction

See
[`recipes::step_log()`](https://recipes.tidymodels.org/reference/step_log.html)
for log transformation.

- [`step_box_cox()`](https://business-science.github.io/timetk/reference/step_box_cox.md)
  [`tidy(`*`<step_box_cox>`*`)`](https://business-science.github.io/timetk/reference/step_box_cox.md)
  : Box-Cox Transformation using Forecast Methods
- [`step_log_interval()`](https://business-science.github.io/timetk/reference/step_log_interval.md)
  [`tidy(`*`<step_log_interval>`*`)`](https://business-science.github.io/timetk/reference/step_log_interval.md)
  : Log Interval Transformation for Constrained Interval Forecasting

### Add Rows to a Time series

- [`step_ts_pad()`](https://business-science.github.io/timetk/reference/step_ts_pad.md)
  [`tidy(`*`<step_ts_pad>`*`)`](https://business-science.github.io/timetk/reference/step_ts_pad.md)
  : Pad: Add rows to fill gaps and go from low to high frequency

### Imputation & Outlier Cleaning

See
[`recipes::step_rollimpute()`](https://recipes.tidymodels.org/reference/step_rollimpute.html)
for rolling imputation.

- [`step_ts_impute()`](https://business-science.github.io/timetk/reference/step_ts_impute.md)
  [`tidy(`*`<step_ts_impute>`*`)`](https://business-science.github.io/timetk/reference/step_ts_impute.md)
  : Missing Data Imputation for Time Series
- [`step_ts_clean()`](https://business-science.github.io/timetk/reference/step_ts_clean.md)
  [`tidy(`*`<step_ts_clean>`*`)`](https://business-science.github.io/timetk/reference/step_ts_clean.md)
  : Clean Outliers and Missing Data for Time Series

## Cross Validation Operations (Rsample & Tune)

**Resampling for time series cross validation using `rsamples`**

### Time Series Cross Validation (Resample Sets)

- [`time_series_split()`](https://business-science.github.io/timetk/reference/time_series_split.md)
  : Simple Training/Test Set Splitting for Time Series
- [`time_series_cv()`](https://business-science.github.io/timetk/reference/time_series_cv.md)
  : Time Series Cross Validation

### Cross Validation Plan Visualization (Resample Sets)

Uses the output of `time_series_cv` or
[`rsample::rolling_origin`](https://rsample.tidymodels.org/reference/rolling_origin.html)

- [`plot_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.md)
  : Visualize a Time Series Resample Plan
- [`tk_time_series_cv_plan()`](https://business-science.github.io/timetk/reference/tk_time_series_cv_plan.md)
  : Time Series Resample Plan Data Preparation

## Index Operations

**Extract and check the date or date-time index.**

- [`tk_index()`](https://business-science.github.io/timetk/reference/tk_index.md)
  [`has_timetk_idx()`](https://business-science.github.io/timetk/reference/tk_index.md)
  : Extract an index of date or datetime from time series objects,
  models, forecasts

## Make Operations

**Make time series sequences.**

- [`tk_make_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_timeseries.md)
  : Intelligent date and date-time sequence creation
- [`tk_make_future_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_future_timeseries.md)
  : Make future time series from existing
- [`tk_make_holiday_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md)
  [`tk_make_weekend_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md)
  [`tk_make_weekday_sequence()`](https://business-science.github.io/timetk/reference/tk_make_holiday_sequence.md)
  : Make daily Holiday and Weekend date sequences

## Get Operations

**Get summaries, frequency, and signatures from the time series index.**

- [`tk_get_timeseries_signature()`](https://business-science.github.io/timetk/reference/tk_get_timeseries.md)
  [`tk_get_timeseries_summary()`](https://business-science.github.io/timetk/reference/tk_get_timeseries.md)
  : Get date features from a time-series index
- [`tk_get_holiday_signature()`](https://business-science.github.io/timetk/reference/tk_get_holiday.md)
  [`tk_get_holidays_by_year()`](https://business-science.github.io/timetk/reference/tk_get_holiday.md)
  : Get holiday features from a time-series index
- [`tk_get_frequency()`](https://business-science.github.io/timetk/reference/tk_get_frequency.md)
  [`tk_get_trend()`](https://business-science.github.io/timetk/reference/tk_get_frequency.md)
  : Automatic frequency and trend calculation from a time series index
- [`tk_get_timeseries_unit_frequency()`](https://business-science.github.io/timetk/reference/tk_get_timeseries_unit_frequency.md)
  : Get the timeseries unit frequency for the primary time scales
- [`tk_get_timeseries_variables()`](https://business-science.github.io/timetk/reference/tk_get_timeseries_variables.md)
  : Get date or datetime variables (column names)

## Diagnostic Operations

**These power the time series plotting functions**

- [`tk_summary_diagnostics()`](https://business-science.github.io/timetk/reference/tk_summary_diagnostics.md)
  : Group-wise Time Series Summary
- [`tk_anomaly_diagnostics()`](https://business-science.github.io/timetk/reference/tk_anomaly_diagnostics.md)
  : Automatic group-wise Anomaly Detection by STL Decomposition
- [`tk_acf_diagnostics()`](https://business-science.github.io/timetk/reference/tk_acf_diagnostics.md)
  : Group-wise ACF, PACF, and CCF Data Preparation
- [`tk_seasonal_diagnostics()`](https://business-science.github.io/timetk/reference/tk_seasonal_diagnostics.md)
  : Group-wise Seasonality Data Preparation
- [`tk_stl_diagnostics()`](https://business-science.github.io/timetk/reference/tk_stl_diagnostics.md)
  : Group-wise STL Decomposition (Season, Trend, Remainder)

## Conversion Operations

**Functions for converting between common time series formats.**

- [`tk_tbl()`](https://business-science.github.io/timetk/reference/tk_tbl.md)
  : Coerce time-series objects to tibble.
- [`tk_ts()`](https://business-science.github.io/timetk/reference/tk_ts.md)
  [`tk_ts_()`](https://business-science.github.io/timetk/reference/tk_ts.md)
  : Coerce time series objects and tibbles with date/date-time columns
  to ts.
- [`tk_xts()`](https://business-science.github.io/timetk/reference/tk_xts.md)
  [`tk_xts_()`](https://business-science.github.io/timetk/reference/tk_xts.md)
  : Coerce time series objects and tibbles with date/date-time columns
  to xts.
- [`tk_zoo()`](https://business-science.github.io/timetk/reference/tk_zoo.md)
  [`tk_zoo_()`](https://business-science.github.io/timetk/reference/tk_zoo.md)
  : Coerce time series objects and tibbles with date/date-time columns
  to xts.
- [`tk_zooreg()`](https://business-science.github.io/timetk/reference/tk_zooreg.md)
  [`tk_zooreg_()`](https://business-science.github.io/timetk/reference/tk_zooreg.md)
  : Coerce time series objects and tibbles with date/date-time columns
  to ts.

## Time Scale Template

**The timescale template is used to automate frequency and trendcycle
calculations.**

- [`set_tk_time_scale_template()`](https://business-science.github.io/timetk/reference/tk_time_scale_template.md)
  [`get_tk_time_scale_template()`](https://business-science.github.io/timetk/reference/tk_time_scale_template.md)
  [`tk_time_scale_template()`](https://business-science.github.io/timetk/reference/tk_time_scale_template.md)
  : Get and modify the Time Scale Template

## Time Series Datasets

**Time series from various forecasting competitions. Domains include
economic, retail, and web (google analytics)**

- [`m4_hourly`](https://business-science.github.io/timetk/reference/m4_hourly.md)
  : Sample of 4 Hourly Time Series Datasets from the M4 Competition
- [`m4_daily`](https://business-science.github.io/timetk/reference/m4_daily.md)
  : Sample of 4 Daily Time Series Datasets from the M4 Competition
- [`m4_weekly`](https://business-science.github.io/timetk/reference/m4_weekly.md)
  : Sample of 4 Weekly Time Series Datasets from the M4 Competition
- [`m4_monthly`](https://business-science.github.io/timetk/reference/m4_monthly.md)
  : Sample of 4 Monthly Time Series Datasets from the M4 Competition
- [`m4_quarterly`](https://business-science.github.io/timetk/reference/m4_quarterly.md)
  : Sample of 4 Quarterly Time Series Datasets from the M4 Competition
- [`m4_yearly`](https://business-science.github.io/timetk/reference/m4_yearly.md)
  : Sample of 4 Yearly Time Series Datasets from the M4 Competition
- [`walmart_sales_weekly`](https://business-science.github.io/timetk/reference/walmart_sales_weekly.md)
  : Sample Time Series Retail Data from the Walmart Recruiting Store
  Sales Forecasting Competition
- [`wikipedia_traffic_daily`](https://business-science.github.io/timetk/reference/wikipedia_traffic_daily.md)
  : Sample Daily Time Series Data from the Web Traffic Forecasting
  (Wikipedia) Competition
- [`bike_sharing_daily`](https://business-science.github.io/timetk/reference/bike_sharing_daily.md)
  : Daily Bike Sharing Data
- [`taylor_30_min`](https://business-science.github.io/timetk/reference/taylor_30_min.md)
  : Half-hourly electricity demand
- [`FANG`](https://business-science.github.io/timetk/reference/FANG.md)
  : Stock prices for the "FANG" stocks.

## Date Utilities

- [`parse_date2()`](https://business-science.github.io/timetk/reference/parse_date2.md)
  [`parse_datetime2()`](https://business-science.github.io/timetk/reference/parse_date2.md)
  : Fast, flexible date and datetime parsing
- [`is_date_class()`](https://business-science.github.io/timetk/reference/is_date_class.md)
  : Check if an object is a date class

## Package Information

- [`timetk`](https://business-science.github.io/timetk/reference/timetk-package.md)
  [`timetk-package`](https://business-science.github.io/timetk/reference/timetk-package.md)
  : timetk: Time Series Analysis in the Tidyverse
