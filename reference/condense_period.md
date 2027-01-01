# Convert the Period to a Lower Periodicity (e.g. Go from Daily to Monthly)

Convert a `data.frame` object from daily to monthly, from minute data to
hourly, and more. This allows the user to easily aggregate data to a
less granular level by taking the value from either the beginning or end
of the period.

## Usage

``` r
condense_period(.data, .date_var, .period = "1 day", .side = c("start", "end"))
```

## Arguments

- .data:

  A `tbl` object or `data.frame`

- .date_var:

  A column containing date or date-time values. If missing, attempts to
  auto-detect date column.

- .period:

  A period to condense the time series to. Time units are condensed
  using
  [`lubridate::floor_date()`](https://lubridate.tidyverse.org/reference/round_date.html)
  or
  [`lubridate::ceiling_date()`](https://lubridate.tidyverse.org/reference/round_date.html).

  The value can be:

  - `second`

  - `minute`

  - `hour`

  - `day`

  - `week`

  - `month`

  - `bimonth`

  - `quarter`

  - `season`

  - `halfyear`

  - `year`

  Arbitrary unique English abbreviations as in the
  [`lubridate::period()`](https://lubridate.tidyverse.org/reference/period.html)
  constructor are allowed:

  - `"1 year"`

  - `"2 months"`

  - `"30 seconds"`

- .side:

  One of "start" or "end". Determines if the first observation in the
  period should be returned or the last.

## Value

A `tibble` or `data.frame`

## See also

Time-Based dplyr functions:

- [`summarise_by_time()`](https://business-science.github.io/timetk/reference/summarise_by_time.md) -
  Easily summarise using a date column.

- [`mutate_by_time()`](https://business-science.github.io/timetk/reference/mutate_by_time.md) -
  Simplifies applying mutations by time windows.

- [`pad_by_time()`](https://business-science.github.io/timetk/reference/pad_by_time.md) -
  Insert time series rows with regularly spaced timestamps

- [`filter_by_time()`](https://business-science.github.io/timetk/reference/filter_by_time.md) -
  Quickly filter using date ranges.

- [`filter_period()`](https://business-science.github.io/timetk/reference/filter_period.md) -
  Apply filtering expressions inside periods (windows)

- [`slice_period()`](https://business-science.github.io/timetk/reference/slice_period.md) -
  Apply slice inside periods (windows)

- `condense_period()` - Convert to a different periodicity

- [`between_time()`](https://business-science.github.io/timetk/reference/between_time.md) -
  Range detection for date or date-time sequences.

- [`slidify()`](https://business-science.github.io/timetk/reference/slidify.md) -
  Turn any function into a sliding (rolling) function

## Examples

``` r
# Libraries
library(dplyr)

# First value in each month
m4_daily %>%
    group_by(id) %>%
    condense_period(.period = "1 month")
#> .date_var is missing. Using: date
#> # A tibble: 323 × 3
#> # Groups:   id [4]
#>    id    date       value
#>    <fct> <date>     <dbl>
#>  1 D10   2014-07-03 2076.
#>  2 D10   2014-08-01 1923.
#>  3 D10   2014-09-01 1908.
#>  4 D10   2014-10-01 2049.
#>  5 D10   2014-11-01 2133.
#>  6 D10   2014-12-01 2244.
#>  7 D10   2015-01-01 2351 
#>  8 D10   2015-02-01 2286.
#>  9 D10   2015-03-01 2291.
#> 10 D10   2015-04-01 2396.
#> # ℹ 313 more rows

# Last value in each month
m4_daily %>%
    group_by(id) %>%
    condense_period(.period = "1 month", .side = "end")
#> .date_var is missing. Using: date
#> # A tibble: 323 × 3
#> # Groups:   id [4]
#>    id    date       value
#>    <fct> <date>     <dbl>
#>  1 D10   2014-07-31 1917.
#>  2 D10   2014-08-31 1921.
#>  3 D10   2014-09-30 2024.
#>  4 D10   2014-10-31 2130 
#>  5 D10   2014-11-30 2217.
#>  6 D10   2014-12-31 2328.
#>  7 D10   2015-01-31 2210.
#>  8 D10   2015-02-28 2293.
#>  9 D10   2015-03-31 2392.
#> 10 D10   2015-04-30 2368.
#> # ℹ 313 more rows


```
