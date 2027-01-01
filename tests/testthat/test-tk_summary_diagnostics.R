test_that("summary diagnostics can express timestamp differences in other units", {
    dates <- as.Date("2024-01-01") + c(0, 7, 28)
    data <- data.frame(date = dates)

    seconds <- tk_summary_diagnostics(data, date)
    days <- tk_summary_diagnostics(data, date, .diff_units = "days")
    diff_cols <- startsWith(names(seconds), "diff.")

    expect_identical(seconds, tk_get_timeseries_summary(dates))
    expect_equal(unlist(days[diff_cols]), unlist(seconds[diff_cols]) / 86400)
    expect_identical(days[!diff_cols], seconds[!diff_cols])

    weeks <- tk_summary_diagnostics(data, date, .diff_units = "weeks")
    expect_equal(weeks$diff.mean, 2)
    months <- tk_summary_diagnostics(data, date, .diff_units = "months")
    years <- tk_summary_diagnostics(data, date, .diff_units = "years")
    expect_equal(months$diff.maximum, 21 / (365.25 / 12))
    expect_equal(years$diff.maximum, 21 / 365.25)
    expect_error(tk_summary_diagnostics(data, date, .diff_units = "fortnights"))
})

test_that("grouped summary diagnostics apply the requested units to each group", {
    data <- data.frame(
        group = rep(c("daily", "weekly"), each = 3),
        date = as.Date("2024-01-01") + c(0, 1, 2, 0, 7, 14)
    )
    grouped <- dplyr::group_by(data, group)

    days <- tk_summary_diagnostics(grouped, date, .diff_units = "days")

    expect_equal(days$diff.median, c(1, 7))
    expect_equal(days$n.obs, c(3L, 3L))
    expect_identical(dplyr::group_vars(days), "group")
})
