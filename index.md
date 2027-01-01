# timetk for R

> Making time series analysis in R easier.

Mission: To make time series analysis in R easier, faster, and more
enjoyable.

## Installation

*Download the development version with latest features*:

``` r

remotes::install_github("business-science/timetk")
```

*Or, download CRAN approved version*:

``` r

install.packages("timetk")
```

## Package Functionality

There are *many* R packages for working with Time Series data. Here’s
how `timetk` compares to the “tidy” time series R packages for data
visualization, wrangling, and feature engineeering (those that leverage
data frames or tibbles).

| Task | [timetk](https://business-science.github.io/timetk/) | [tsibble](https://tsibble.tidyverts.org/index.html) | [feasts](https://feasts.tidyverts.org/index.html) | [tibbletime (retired)](https://business-science.github.io/tibbletime/) |
|----|----|----|----|----|
| **Structure** |  |  |  |  |
| Data Structure | tibble (tbl) | tsibble (tbl_ts) | tsibble (tbl_ts) | tibbletime (tbl_time) |
| [**Visualization**](https://business-science.github.io/timetk/articles/TK04_Plotting_Time_Series.html) |  |  |  |  |
| Interactive Plots (plotly) | ✅ | ❌ | ❌ | ❌ |
| Static Plots (ggplot) | ✅ | ❌ | ✅ | ❌ |
| [Time Series](https://business-science.github.io/timetk/articles/TK04_Plotting_Time_Series.html) | ✅ | ❌ | ✅ | ❌ |
| [Correlation, Seasonality](https://business-science.github.io/timetk/articles/TK05_Plotting_Seasonality_and_Correlation.html) | ✅ | ❌ | ✅ | ❌ |
| [**Data Wrangling**](https://business-science.github.io/timetk/articles/TK07_Time_Series_Data_Wrangling.html) |  |  |  |  |
| Time-Based Summarization | ✅ | ❌ | ❌ | ✅ |
| Time-Based Filtering | ✅ | ❌ | ❌ | ✅ |
| Padding Gaps | ✅ | ✅ | ❌ | ❌ |
| Low to High Frequency | ✅ | ❌ | ❌ | ❌ |
| Imputation | ✅ | ✅ | ❌ | ❌ |
| Sliding / Rolling | ✅ | ✅ | ❌ | ✅ |
| **Machine Learning** |  |  |  |  |
| [Time Series Machine Learning](https://business-science.github.io/timetk/articles/TK03_Forecasting_Using_Time_Series_Signature.html) | ✅ | ❌ | ❌ | ❌ |
| [Anomaly Detection](https://business-science.github.io/timetk/articles/TK08_Automatic_Anomaly_Detection.html) | ✅ | ❌ | ❌ | ❌ |
| [Clustering](https://business-science.github.io/timetk/articles/TK09_Clustering.html) | ✅ | ❌ | ❌ | ❌ |
| [**Feature Engineering (recipes)**](https://business-science.github.io/timetk/articles/TK03_Forecasting_Using_Time_Series_Signature.html) |  |  |  |  |
| Date Feature Engineering | ✅ | ❌ | ❌ | ❌ |
| Holiday Feature Engineering | ✅ | ❌ | ❌ | ❌ |
| Fourier Series | ✅ | ❌ | ❌ | ❌ |
| Smoothing & Rolling | ✅ | ❌ | ❌ | ❌ |
| Padding | ✅ | ❌ | ❌ | ❌ |
| Imputation | ✅ | ❌ | ❌ | ❌ |
| **Cross Validation (rsample)** |  |  |  |  |
| [Time Series Cross Validation](https://business-science.github.io/timetk/reference/time_series_cv.html) | ✅ | ❌ | ❌ | ❌ |
| [Time Series CV Plan Visualization](https://business-science.github.io/timetk/reference/plot_time_series_cv_plan.html) | ✅ | ❌ | ❌ | ❌ |
| **More Awesomeness** |  |  |  |  |
| [Making Time Series (Intelligently)](https://business-science.github.io/timetk/articles/TK02_Time_Series_Date_Sequences.html) | ✅ | ✅ | ❌ | ✅ |
| [Handling Holidays & Weekends](https://business-science.github.io/timetk/articles/TK02_Time_Series_Date_Sequences.html) | ✅ | ❌ | ❌ | ❌ |
| [Class Conversion](https://business-science.github.io/timetk/articles/TK00_Time_Series_Coercion.html) | ✅ | ✅ | ❌ | ❌ |
| [Automatic Frequency & Trend](https://business-science.github.io/timetk/articles/TK06_Automatic_Frequency_And_Trend_Selection.html) | ✅ | ❌ | ❌ | ❌ |

## Getting Started

- [Visualizing Time
  Series](https://business-science.github.io/timetk/articles/TK04_Plotting_Time_Series.html)

- [Wrangling Time
  Series](https://business-science.github.io/timetk/articles/TK07_Time_Series_Data_Wrangling.html)

- [Full Time Series Machine Learning and Feature Engineering
  Tutorial](https://business-science.github.io/timetk/articles/TK03_Forecasting_Using_Time_Series_Signature.html)

- [API Documentation](https://business-science.github.io/timetk/) for
  articles and a [complete list of function
  references](https://business-science.github.io/timetk/reference/index.html).

## Summary

Timetk is an amazing package that is part of the `modeltime` ecosystem
for time series analysis and forecasting. The forecasting system is
extensive, and it can take a long time to learn:

- Many algorithms
- Ensembling and Resampling
- Machine Learning
- Deep Learning
- Scalable Modeling: 10,000+ time series

Your probably thinking how am I ever going to learn time series
forecasting. Here’s the solution that will save you years of struggling.

## Take the High-Performance Forecasting Course

> Become the forecasting expert for your organization

[![High-Performance Time Series Forecasting
Course](https://www.filepicker.io/api/file/bKyqVAi5Qi64sS05QYLk)](https://university.business-science.io/p/ds4b-203-r-high-performance-time-series-forecasting/)

[*High-Performance Time Series
Course*](https://university.business-science.io/p/ds4b-203-r-high-performance-time-series-forecasting/)

### Time Series is Changing

Time series is changing. **Businesses now need 10,000+ time series
forecasts every day.** This is what I call a *High-Performance Time
Series Forecasting System (HPTSF)* - Accurate, Robust, and Scalable
Forecasting.

**High-Performance Forecasting Systems will save companies by improving
accuracy and scalability.** Imagine what will happen to your career if
you can provide your organization a “High-Performance Time Series
Forecasting System” (HPTSF System).

### How to Learn High-Performance Time Series Forecasting

I teach how to build a HPTFS System in my [**High-Performance Time
Series Forecasting
Course**](https://university.business-science.io/p/ds4b-203-r-high-performance-time-series-forecasting).
You will learn:

- **Time Series Machine Learning** (cutting-edge) with `Modeltime` - 30+
  Models (Prophet, ARIMA, XGBoost, Random Forest, & many more)
- **Deep Learning** with `GluonTS` (Competition Winners)
- **Time Series Preprocessing**, Noise Reduction, & Anomaly Detection
- **Feature engineering** using lagged variables & external regressors
- **Hyperparameter Tuning**
- **Time series cross-validation**
- **Ensembling** Multiple Machine Learning & Univariate Modeling
  Techniques (Competition Winner)
- **Scalable Forecasting** - Forecast 1000+ time series in parallel
- and more.

Become the Time Series Expert for your organization.

  

[Take the High-Performance Time Series Forecasting
Course](https://university.business-science.io/p/ds4b-203-r-high-performance-time-series-forecasting)

## Acknowledgements

The `timetk` package wouldn’t be possible without other amazing time
series packages.

- `stats` - Basically every `timetk` function that uses a period
  (frequency) argument owes it to
  [`ts()`](https://rdrr.io/r/stats/ts.html).
  - [`plot_acf_diagnostics()`](https://business-science.github.io/timetk/reference/plot_acf_diagnostics.md):
    Leverages [`stats::acf()`](https://rdrr.io/r/stats/acf.html),
    [`stats::pacf()`](https://rdrr.io/r/stats/acf.html) &
    [`stats::ccf()`](https://rdrr.io/r/stats/acf.html)
  - [`plot_stl_diagnostics()`](https://business-science.github.io/timetk/reference/plot_stl_diagnostics.md):
    Leverages [`stats::stl()`](https://rdrr.io/r/stats/stl.html)
- [lubridate](https://lubridate.tidyverse.org/): `timetk` makes heavy
  use of `floor_date()`, `ceiling_date()`, and `duration()` for
  “time-based phrases”.
  - Add and Subtract Time (`%+time%` & `%-time%`):
    `"2012-01-01" %+time% "1 month 4 days"` uses `lubridate` to
    intelligently offset the day
- [xts](https://github.com/joshuaulrich/xts): Used to calculate
  periodicity and fast lag automation.
- [forecast (retired)](https://pkg.robjhyndman.com/forecast/): Possibly
  my favorite R package of all time. It’s based on `ts`, and its
  predecessor is the `tidyverts` (`fable`, `tsibble`, `feasts`, and
  `fabletools`).
  - The
    [`ts_impute_vec()`](https://business-science.github.io/timetk/reference/ts_impute_vec.md)
    function for low-level vectorized imputation using STL + Linear
    Interpolation uses `na.interp()` under the hood.
  - The
    [`ts_clean_vec()`](https://business-science.github.io/timetk/reference/ts_clean_vec.md)
    function for low-level vectorized imputation using STL + Linear
    Interpolation uses `tsclean()` under the hood.
  - Box Cox transformation
    [`auto_lambda()`](https://business-science.github.io/timetk/reference/box_cox_vec.md)
    uses `BoxCox.Lambda()`.  
- [tibbletime
  (retired)](https://business-science.github.io/tibbletime/): While
  `timetk` does not import `tibbletime`, it uses much of the innovative
  functionality to interpret time-based phrases:
  - [`tk_make_timeseries()`](https://business-science.github.io/timetk/reference/tk_make_timeseries.md) -
    Extends [`seq.Date()`](https://rdrr.io/r/base/seq.Date.html) and
    [`seq.POSIXt()`](https://rdrr.io/r/base/seq.POSIXt.html) using a
    simple phase like “2012-02” to populate the entire time series from
    start to finish in February 2012.
  - [`filter_by_time()`](https://business-science.github.io/timetk/reference/filter_by_time.md),
    [`between_time()`](https://business-science.github.io/timetk/reference/between_time.md) -
    Uses innovative endpoint detection from phrases like “2012”
  - [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
    is basically `rollify()` using `slider` (see below).
- [slider](https://slider.r-lib.org/): A powerful R package that
  provides a `purrr`-syntax for complex rolling (sliding) calculations.
  - [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md)
    uses
    [`slider::pslide`](https://slider.r-lib.org/reference/slide2.html)
    under the hood.
  - [`slidify_vec()`](https://business-science.github.io/timetk/reference/slidify_vec.md)
    uses
    [`slider::slide_vec()`](https://slider.r-lib.org/reference/slide.html)
    for simple vectorized rolls (slides).
- [padr](https://edwinth.github.io/padr/): Used for padding time series
  from low frequency to high frequency and filling in gaps.
  - The
    [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md)
    function is a wrapper for
    [`padr::pad()`](https://edwinth.github.io/padr/reference/pad.html).
  - See the
    [`step_ts_pad()`](https://business-science.github.io/timetk/reference/step_ts_pad.md)
    to apply padding as a preprocessing recipe!
- [TSstudio](https://github.com/RamiKrispin/TSstudio): This is the best
  interactive time series visualization tool out there. It leverages the
  `ts` system, which is the same system the `forecast` R package uses. A
  ton of inspiration for visuals came from using `TSstudio`.
