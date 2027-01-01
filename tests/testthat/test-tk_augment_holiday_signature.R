test_that("adjacent indicators use calendar days and retain input rows", {
    input <- tibble::tibble(
        store = c("a", "b", "a", "b", "a", "a"),
        date = as.Date(c("2022-12-27", "2022-12-31", "2022-12-25",
                         "2022-12-31", "2022-12-26", "2023-01-01"))
    ) %>% dplyr::group_by(store)

    result <- tk_augment_holiday_signature(
        input, date, "^US_(NewYearsDay|ChristmasDay)$", "none", "NYSE",
        .include_adjacent = TRUE
    )

    expect_equal(dplyr::group_vars(result), "store")
    expect_identical(result$date, input$date)
    expect_equal(result$US_NewYearsDay_before, c(0, 1, 0, 1, 0, 0))
    expect_equal(result$US_ChristmasDay, c(0, 0, 1, 0, 0, 0))
    expect_equal(result$US_ChristmasDay_after, c(0, 0, 0, 0, 1, 0))
    expect_equal(result$exch_NYSE, c(0, 0, 0, 0, 1, 0))
    expect_equal(result$exch_NYSE_before, c(0, 0, 1, 0, 0, 1))
    expect_equal(result$exch_NYSE_after, c(1, 0, 0, 0, 0, 0))

    default <- tk_augment_holiday_signature(
        input, date, "^US_(NewYearsDay|ChristmasDay)$", "none", "NYSE"
    )
    expect_identical(dplyr::select(result, dplyr::all_of(names(default))), default)
})

test_that("adjacent indicators use the next calendar year in sparse date-time data", {
    moment <- as.POSIXct("2022-12-31 23:45:00", tz = "America/New_York")
    input <- tibble::tibble(moment = moment)
    result <- tk_augment_holiday_signature(
        input, moment, "^US_NewYearsDay$", "none", "none", .include_adjacent = TRUE
    )
    expect_identical(result$moment, moment)
    expect_equal(result$US_NewYearsDay, 0)
    expect_equal(result$US_NewYearsDay_before, 1)
    expect_equal(result$US_NewYearsDay_after, 0)

    expect_identical(tk_augment_holiday_signature(
        input, moment, "^$", "none", "none", .include_adjacent = TRUE
    ), input)
    expect_error(tk_augment_holiday_signature(input, moment, .include_adjacent = NA),
                 "must be TRUE or FALSE", fixed = TRUE)
})
