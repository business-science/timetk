# Get date or datetime variables (column names)

Get date or datetime variables (column names)

## Usage

``` r
tk_get_timeseries_variables(data)
```

## Arguments

- data:

  An object of class `data.frame`

## Value

`tk_get_timeseries_variables` returns a vector containing column names
of date-like classes.

## Details

`tk_get_timeseries_variables` returns the column names of date or
datetime variables in a data frame. Classes that meet criteria for
return include those that inherit `POSIXt`, `Date`,
[`zoo::yearmon`](https://rdrr.io/pkg/zoo/man/yearmon.html),
[`zoo::yearqtr`](https://rdrr.io/pkg/zoo/man/yearqtr.html). Function was
adapted from `padr:::get_date_variables()`. See [padr
helpers.R](https://github.com/EdwinTh/padr/blob/master/R/helpers.R)

## Examples

``` r
library(dplyr)

FANG %>%
    tk_get_timeseries_variables()
#> [1] "date"
```
