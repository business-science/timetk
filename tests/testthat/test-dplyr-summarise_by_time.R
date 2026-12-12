test_that("summarise_by_time can name the date bucket from a template", {
    data <- dplyr::tibble(
        group = c("a", "a", "b"),
        date = as.Date(c("2026-01-02", "2026-03-02", "2026-04-02")),
        volume = c(1, 2, 3)
    )
    data <- dplyr::group_by(data, group)

    original <- suppressMessages(summarise_by_time(data, date, "quarter", total = sum(volume)))
    renamed <- suppressMessages(summarise_by_time(
        data, c("{.date_var}_{.by}" = date), "quarter", total = sum(volume)
    ))

    expect_named(renamed, c("group", "date_quarter", "total"))
    expect_identical(renamed, dplyr::rename(original, date_quarter = date))
    expect_identical(dplyr::group_vars(renamed), "group")

    retained <- summarise_by_time(data, c("{.by}_{.date_var}" = date), "quarter",
                                  total = sum(volume), .groups = "keep")
    expect_identical(dplyr::group_vars(retained), c("group", "quarter_date"))
})

test_that("named date selections preserve existing summary names", {
    data <- dplyr::tibble(date = as.Date("2026-01-02"), value = 2)

    result <- summarize_by_time(data, c(value = date), "month", .date_name = dplyr::n())
    expect_named(result, c("value", ".date_name"))
    expect_identical(result$value, as.Date("2026-01-01"))
    expect_identical(result$.date_name, 1L)

    expect_message(default <- summarize_by_time(data, .date_name = "label"),
                   ".date_var is missing. Using: date", fixed = TRUE)
    expect_named(default, c("date", ".date_name"))
    expect_identical(default$.date_name, "label")
})

test_that("summarise_by_time requires one non-empty date bucket name", {
    data <- dplyr::tibble(date = as.Date("2026-01-02"), value = 2)

    expect_error(summarise_by_time(data, c(first = date, second = date), total = sum(value)),
                 "must select exactly one date column", fixed = TRUE)
    expect_error(summarise_by_time(data, c("{.by}" = date), c("day", "week"), total = sum(value)),
                 "must produce one non-empty column name", fixed = TRUE)
    expect_error(summarise_by_time(data, missing_date, total = sum(value)),
                 "Column does not exist in .data", fixed = TRUE)
    expect_error(summarise_by_time(data, c(total = date), total = sum(value)),
                 "Names must be unique", fixed = TRUE)
})
