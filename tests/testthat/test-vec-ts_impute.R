test_that("spline interpolation fills gaps in a curved series", {
    x <- c(NA, 1, 4, NA, 16, 25, NA)
    expect_equal(ts_impute_vec(x, method = "spline"), (0:6)^2)
    expect_equal(ts_impute_vec(x, method = "spline", lambda = 0.5), (0:6)^2)
})

test_that("spline interpolation handles short and complete series", {
    expect_identical(ts_impute_vec(numeric(), method = "spline"), numeric())
    expect_identical(ts_impute_vec(c(NA_real_, NA_real_), method = "spline"), rep(NA_real_, 2))
    expect_equal(ts_impute_vec(c(NA, 4, NA), method = "spline"), rep(4, 3))
    expect_warning(imputed <- ts_impute_vec(c(NA, 4, NA), method = "spline", lambda = "auto"), NA)
    expect_equal(imputed, rep(4, 3))
    expect_equal(ts_impute_vec(c(NA, -4, NA), method = "spline", lambda = 0.5), rep(-4, 3))
    expect_identical(ts_impute_vec(c(NA, -4, NA), method = "spline", lambda = -0.5), c(NA, -4, NA))
    expect_identical(ts_impute_vec(1:3, method = "spline"), c(1, 2, 3))
    expect_error(ts_impute_vec(c(1, NA, 3), period = 4, method = "spline"), "period = 1", fixed = TRUE)
})

test_that("linear interpolation remains the default", {
    x <- c(1, 4, NA, 16, 25)
    expect_equal(ts_impute_vec(x), c(1, 4, 10, 16, 25))
    expect_identical(ts_impute_vec(x, method = "linear"), ts_impute_vec(x))

    seasonal <- rep(c(1, 4, 2, 3), 5)
    seasonal[7] <- NA_real_
    reference <- forecast::na.interp(stats::ts(seasonal, frequency = 4), linear = FALSE)
    expect_equal(ts_impute_vec(seasonal, period = 4, method = "linear"), as.numeric(reference))
})
