test_that("static time series smooths use the configured line width", {
    rlang::local_options(lifecycle_verbosity = "error")

    data <- data.frame(
        date   = as.Date("2024-01-01") + 0:29,
        value  = sin((0:29) / 4) + 0:29,
        series = rep(c("A", "B"), each = 15)
    )

    expect_error(
        plot <- plot_time_series(data, date, value, .interactive = FALSE,
                                 .smooth_size = 1.4),
        NA
    )
    expect_error(
        colored <- plot_time_series(data, date, value, .color_var = series,
                                    .interactive = FALSE, .smooth_size = 1.4),
        NA
    )

    expect_equal(unique(ggplot2::layer_data(plot, 2)$linewidth), 1.4)
    expect_equal(unique(ggplot2::layer_data(colored, 2)$linewidth), 1.4)
})
