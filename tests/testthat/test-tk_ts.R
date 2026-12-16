context("Test tk_ts")
library(dplyr)
FB_tbl <- FANG %>% dplyr::filter(symbol == "FB")
FB_xts <- tk_xts(FB_tbl, silent = TRUE)
FB_zoo <- tk_zoo(FB_tbl, silent = TRUE)

# FUNCTION: tk_ts -----

# tbl to ts -----
test_that("tbl to ts test returns ts with correct rows and columns.", {
    # Use date column to specify order
    test_ts_1 <- tk_ts(FB_tbl, select = -c(date, symbol), frequency = 252, start = 2015)
    expect_equal(nrow(test_ts_1), 1008)
    expect_equal(ncol(test_ts_1), 6)

    # Reverse coercion
    expect_tz_warning(test_ts_2 <- tk_tbl(test_ts_1, rename_index = "date", timetk_idx = TRUE))
    expect_identical(FB_tbl %>% dplyr::select(-symbol), test_ts_2)

    # Auto-drop columns
    expect_warning(tk_ts(FB_tbl, frequency = 252, start = 2015)) # dropping date column

    # NSE
    select     <- "adjusted"
    test_ts_3 <- tk_ts_(FB_tbl, select = select, frequency = 252, start = 2015)
    expect_equal(nrow(test_ts_3), 1008)
    expect_equal(ncol(test_ts_3), 1)
    expect_equal(colnames(test_ts_3), select)

})

# xts to ts -----
test_that("xts to ts test returns ts with correct rows and columns.", {
    # Use date column to specify order
    test_ts_4 <- tk_ts(FB_xts, frequency = 252, start = 2015)
    expect_equal(nrow(test_ts_4), 1008)
    expect_equal(ncol(test_ts_4), 6)

    # Reverse coercion
    expect_tz_warning(test_ts_5 <- test_ts_4 %>% tk_xts())
    expect_identical(FB_xts, test_ts_5)

    # Warning if using select field
    expect_warning(tk_ts(FB_xts, select = -date, frequency = 252, start = 2015))  # only for use with data.frames

    # Error if using date_var field
    expect_error(tk_ts(FB_xts, date_var = date,
                       freq = 252, start = 2015)) # date_var not used

})

# zoo to ts -----
test_that("zoo to ts test returns ts with correct rows and columns.", {
    # Use date column to specify order
    test_ts_6 <- tk_ts(FB_zoo, frequency = 252, start = 2015)
    expect_equal(nrow(test_ts_6), 1008)
    expect_equal(ncol(test_ts_6), 6)

    # Reverse coercion
    test_ts_7 <- test_ts_6 %>%
        tk_zoo()
    expect_identical(FB_zoo, test_ts_7)

    # Warning if using select field
    expect_warning(tk_ts(FB_xts, select = -date,
                         frequency = 252, start = 2015))  # only for use with data.frames

    # Warning if using date_var field
    expect_error(tk_ts(FB_xts, date_var = date,
                       freq = 252, start = 2015)) # date_var not used

})

test_that("automatic start uses the dates of each monthly series", {
    july <- tibble::tibble(
        date = as.Date(c("2016-09-01", "2016-07-01", "2016-08-01")),
        value = c(30, 10, 20)
    )
    january <- tibble::tibble(
        date = zoo::as.yearmon(c("Jan 2017", "Feb 2017", "Mar 2017")),
        value = c(10, 20, 30)
    )

    jul_ts <- tk_ts(july, select = value, start = "auto", frequency = 12)
    jan_ts <- tk_ts(january, select = value, start = "auto", frequency = 12)
    expect_equal(stats::start(jul_ts), c(2016, 7))
    expect_equal(stats::start(jan_ts), c(2017, 1))
    expect_equal(as.numeric(jul_ts), c(10, 20, 30))
    expect_equal(stats::start(tk_ts(july, select = value, frequency = 12)), c(1, 1))
    expect_equal(stats::start(tk_ts(july, select = value, frequency = 12, start = c(2000, 3))), c(2000, 3))
    expect_equal(stats::start(tk_ts(july, select = value, frequency = 12, end = c(2000, 3))), c(2000, 1))
})

test_that("automatic start handles yearly and quarterly calendars", {
    annual <- tibble::tibble(date = as.Date(c("2023-06-01", "2024-06-01")), value = c(1, 2))
    expect_equal(stats::start(tk_ts(annual, select = value, start = "auto")), c(2023, 1))

    quarterly <- tibble::tibble(
        date = as.POSIXct(c("2023-12-31 23:30:00", "2024-03-31 23:30:00"), tz = "America/Los_Angeles"),
        value = c(1, 2)
    )
    quarter_ts <- tk_ts_(quarterly, select = "value", start = "auto", deltat = 1 / 4)
    expect_equal(stats::start(quarter_ts), c(2023, 4))
    expect_equal(stats::end(quarter_ts), c(2024, 1))
})

test_that("automatic start rejects ambiguous calendar series", {
    monthly <- tibble::tibble(date = as.Date(c("2023-01-01", "2023-03-01")), value = c(1, 2))
    expect_error(tk_ts(monthly, start = "auto", frequency = 12), "one observation per consecutive")

    monthly$date[2] <- as.Date("2023-01-31")
    expect_error(tk_ts(monthly, start = "auto", frequency = 12), "one observation per consecutive")
    monthly$date[2] <- NA
    expect_error(tk_ts(monthly, start = "auto", frequency = 12), "one observation per consecutive")
    expect_error(tk_ts(monthly, start = "auto", frequency = 52), "frequency of 1, 4, or 12")
    expect_error(tk_ts(c(1, 2), start = "auto"), "requires a data frame")
})
