test_that("log_interval_vec preserves missing values when na.rm is true", {
    x <- c(first = 1, holdout = NA_real_, last = 3)
    expected <- c(first = 0, holdout = NA_real_, last = 0)
    expected[c(1, 3)] <- log_interval_vec(x[c(1, 3)], silent = TRUE)

    expect_equal(log_interval_vec(x, na.rm = TRUE, silent = TRUE), expected)
    expect_equal(
        log_interval_inv_vec(
            log_interval_vec(x, limit_lower = 0, limit_upper = 4, na.rm = TRUE, silent = TRUE),
            limit_lower = 0,
            limit_upper = 4
        ),
        x
    )
    expect_equal(log_interval_vec(c(NA_real_, NA_real_), na.rm = TRUE), rep(NA_real_, 2))
    expect_error(log_interval_vec(x, silent = TRUE), "Missing values detected")
    expect_error(log_interval_vec(c(NA_real_, 0), na.rm = TRUE), "x <= 0", fixed = TRUE)
})
