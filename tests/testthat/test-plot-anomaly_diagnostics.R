test_that("anomaly diagnostics plot outliers without deprecated aesthetics", {
    days <- 0:83
    series <- data.frame(
        date = as.Date("2025-01-01") + days,
        value = sin(2 * pi * days / 7) + days / 100
    )
    series$value[25] <- series$value[25] + 10

    original_options <- options(lifecycle_verbosity = "error")
    plot <- tryCatch(
        plot_anomaly_diagnostics(
            series, date, value, .frequency = 7, .trend = 21,
            .message = FALSE, .interactive = FALSE
        ),
        finally = options(original_options)
    )

    outliers <- plot$data$date[plot$data$anomaly == "Yes"]
    points <- ggplot2::layer_data(plot, 3L)
    expect_true(length(outliers) > 0L)
    expect_equal(points$x, as.numeric(outliers))
    expect_true(all(points$colour == "#e31a1c"))
})
