test_that("monthly indexes produce numeric Fourier terms with a yearly cycle", {
    dates <- seq.Date(as.Date("2010-01-01"), as.Date("2012-01-01"), by = "month")
    index <- zoo::as.yearmon(dates)
    result <- tk_augment_fourier(tibble::tibble(date = index), date, .periods = 12, .K = 3)
    phase <- 2 * pi * (seq_along(index) - 1) / 12

    expect_identical(result$date, index)
    expect_equal(result$date_sin12_K1, sin(phase), tolerance = 1e-10)
    expect_equal(result$date_cos12_K3, cos(3 * phase), tolerance = 1e-10)
})

test_that("quarterly indexes keep their phase within the year", {
    dates <- seq.Date(as.Date("2010-04-01"), as.Date("2012-01-01"), by = "quarter")
    index <- zoo::as.yearqtr(dates)
    result <- tk_augment_fourier(tibble::tibble(date = index), date, .periods = 4)
    phase <- 2 * pi * seq_along(index) / 4

    expect_identical(result$date, index)
    expect_equal(result$date_sin4_K1, sin(phase), tolerance = 1e-10)
    expect_equal(result$date_cos4_K1, cos(phase), tolerance = 1e-10)
})
