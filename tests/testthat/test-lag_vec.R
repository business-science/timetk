test_that("lag_vec and lead_vec preserve the type of categorical vectors", {
    days <- c("holiday", "workday", "weekend")
    ordered_days <- ordered(days, levels = days)

    expect_identical(lag_vec(days), c(NA_character_, "holiday", "workday"))
    expect_identical(lead_vec(ordered_days), ordered_days[c(2, 3, NA)])
    expect_identical(lag_vec(days, lag = 4), rep(NA_character_, 3))
    expect_identical(lead_vec(ordered_days, lag = -4), ordered_days[rep(NA_integer_, 3)])
    expect_identical(lag_vec(character()), character())
})

test_that("categorical lags and leads retain their type in short groups", {
    data <- dplyr::group_by(
        tibble::tibble(id = c(1, 1, 2), day = factor(c("holiday", "workday", "workday"))),
        id
    )
    missing_days <- data$day[rep(NA_integer_, nrow(data))]

    expect_identical(tk_augment_lags(data, day, .lags = 3)$day_lag3, missing_days)
    expect_identical(tk_augment_leads(data, day, .lags = -3)$day_lead3, missing_days)
})
