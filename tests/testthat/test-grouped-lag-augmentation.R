test_that("grouped lags preserve first-seen groups and chronology within them", {
    data <- tibble::tibble(
        value = 1:6,
        id = c("b", "a", "b", "c", "a", "c"),
        key = c(2L, 1L, 2L, 1L, 1L, 1L)
    ) %>% dplyr::group_by(key, id)

    result <- tk_augment_lags(data, value, .lags = c(1L, 0L, -1L))
    expect_identical(names(result), c("id", "key", "value", "value_lag1", "value_lag0", "value_lag-1"))
    expect_identical(result$value, c(1L, 3L, 2L, 5L, 4L, 6L))
    expect_identical(result$value_lag1, c(NA_integer_, 1L, NA_integer_, 2L, NA_integer_, 4L))
    expect_identical(result$value_lag0, result$value)
    expect_identical(result$`value_lag-1`, c(3L, NA_integer_, 5L, NA_integer_, 6L, NA_integer_))
    expect_identical(dplyr::group_vars(result), c("key", "id"))

    leads <- tk_augment_leads(data, value, .lags = c(-1L, 1L))
    expect_identical(leads$value_lead1, result$`value_lag-1`)
    expect_identical(leads$value_lag1, result$value_lag1)
})

test_that("grouped lags retain custom names and empty factor groups", {
    labels <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
    data <- tibble::tibble(value = c("p", "q", "r"), id = labels) %>%
        dplyr::group_by(id, .drop = FALSE)
    result <- tk_augment_lags(data, dplyr::all_of("value"), .lags = 1L, .names = "previous")

    expect_identical(result$value, c("p", "r", "q"))
    expect_identical(result$previous, c(NA_character_, "p", NA_character_))
    expect_identical(dplyr::group_rows(result), dplyr::group_rows(dplyr::group_by(result, id, .drop = FALSE)))
})
