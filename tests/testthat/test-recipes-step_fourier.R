test_that("Fourier recipes support historical dates", {
    x <- as.Date("0001-07-01", format = "%Y-%m-%d") + 0:5
    data <- tibble::tibble(date = x)
    recipe <- step_fourier(recipes::recipe(~ date, data = data), date, period = 4, K = 1)
    result <- recipes::juice(recipes::prep(recipe))
    phase <- 2 * pi * (as.numeric(x) %% 4) / 4

    expect_identical(result$date, x)
    expect_equal(result$date_sin4_K1, sin(phase))
    expect_equal(result$date_cos4_K1, cos(phase))
})

test_that("Fourier vectors support timestamps beyond the integer range", {
    x <- as.POSIXct("2040-01-01", tz = "UTC") + 0:3

    expect_equal(fourier_vec(x, period = 4, type = "cos"),
                 c(1, 0, -1, 0), tolerance = 1e-6)
})

test_that("Fourier vectors preserve whole-second timestamp precision", {
    x <- as.POSIXct(c(-1.75, -0.25, 0.25, 1.75), origin = "1970-01-01", tz = "UTC")

    expect_equal(fourier_vec(x, period = 4, type = "sin", scale_factor = 1),
                 c(-1, 0, 0, 1))
})
