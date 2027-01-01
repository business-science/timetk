test_that("rolling columns vary by input column first, then period", {
    data <- tibble::tibble(x = 1:4, y = 10 * x)
    result <- tk_augment_slidify(data, c(x, y), 2:3, mean, .align = "right")

    expect_named(result, c("x", "y", "x_roll_2", "y_roll_2", "x_roll_3", "y_roll_3"))

    custom <- tk_augment_slidify(
        data, c(x, y), 2:3, mean, .align = "right",
        .names = c("x2", "y2", "x3", "y3")
    )
    expect_equal(custom$x2, c(NA, 1.5, 2.5, 3.5))
    expect_equal(custom$y2, c(NA, 15, 25, 35))
    expect_equal(custom$x3, c(NA, NA, 2, 3))
    expect_equal(custom$y3, c(NA, NA, 20, 30))
})
