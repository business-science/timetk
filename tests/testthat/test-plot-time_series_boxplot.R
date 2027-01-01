test_that("millisecond periods produce separate time series boxplots", {
    origin <- as.POSIXct("2025-01-01", tz = "UTC")
    data <- data.frame(time = origin + seq(0.025, 0.375, by = 0.05), value = 1:8)

    actual <- plot_time_series_boxplot(
        data, time, value, .period = "100 milliseconds",
        .interactive = FALSE, .smooth = FALSE
    )
    seconds <- plot_time_series_boxplot(
        data, time, value, .period = "0.1 seconds",
        .interactive = FALSE, .smooth = FALSE
    )

    expect_equal(actual$data$.box_group, seconds$data$.box_group)
    expect_equal(nrow(ggplot2::ggplot_build(actual)$data[[1]]), 4)
})
