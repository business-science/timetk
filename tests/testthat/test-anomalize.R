test_that("anomalize caps detection and cleaning in each series", {
    set.seed(171)
    index <- seq_len(48)
    values <- sin(2 * pi * index / 6) + rnorm(length(index), sd = 0.2)
    values[c(12, 26, 38)] <- values[c(12, 26, 38)] + c(10, 20, 30)
    series <- tibble::tibble(
        date = as.Date("2020-01-01") + index,
        value = values
    )
    run <- function(data, cap) {
        anomalize(data, date, value, .frequency = 6, .trend = 13,
                  .iqr_alpha = 1, .max_anomalies = cap, .message = FALSE)
    }
    uncapped <- run(series, 1)
    expect_gt(sum(uncapped$anomaly == "Yes"), 1)
    expected <- which.max(ifelse(uncapped$anomaly == "Yes", uncapped$anomaly_score, -Inf))

    capped <- run(series, 0.04)
    expect_equal(which(capped$anomaly == "Yes"), expected)
    expect_equal(which(capped$anomaly_direction != 0), expected)
    expect_equal(unname(capped$observed_clean[-expected]), unname(capped$observed[-expected]))
    expect_equal(capped$recomposed_l1, uncapped$recomposed_l1)
    expect_equal(capped$recomposed_l2, uncapped$recomposed_l2)

    groups <- dplyr::bind_rows(a = series, b = series, .id = "series")
    grouped <- run(dplyr::group_by(groups, series), 0.04)
    expect_equal(as.integer(tapply(grouped$anomaly == "Yes", grouped$series, sum)), c(1L, 1L))
    expect_true(all(run(series, 0)$anomaly == "No"))
})

test_that("the cap ranks IQR candidates consistently and keeps input order", {
    values <- c(rep(0, 18), -10, 10)
    result <- iqr_2(values, max_anoms = 0.05)
    expect_identical(result$anomaly, unname(iqr_vec(values, max_anoms = 0.05)))
    expect_identical(which(result$anomaly == "Yes"), 19L)
    expect_equal(result$anomaly_direction[c(19, 20)], c(-1, 0))
})

test_that("missing observations are never selected by the anomaly cap", {
    result <- iqr_2(c(rep(0, 17), -10, 10, NA_real_), max_anoms = 0.05)
    expect_identical(which(result$anomaly == "Yes"), 18L)
    expect_equal(result$anomaly_direction[20], 0)
    expect_error(iqr_2(1:10, max_anoms = NA_real_), "between 0 and 1")
})
