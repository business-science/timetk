test_that("month subtraction distinguishes nonexistent dates from leap days", {
    expect_warning(result <- "2022-08-30" %-time% "18 months", "Missing values")
    expect_true(is.na(result))
    expect_equal(subtract_time(as.Date("2021-08-29"), "18 months"), as.Date("2020-02-29"))
    expect_equal(lubridate::add_with_rollback(as.Date("2022-08-30"), lubridate::period(month = -18)),
                 as.Date("2021-02-28"))
})
