test_that("descriptive_stats computes correctly", {
  df <- dplyr::tibble(x = c(1, 2, 3, 4, 5), y = c(10, 20, 30, 40, 50))
  result <- descriptive_stats(df, c("x", "y"))

  expect_equal(nrow(result), 2)
  expect_equal(result$mean[result$variable == "x"], 3)
  expect_equal(result$median[result$variable == "y"], 30)
  expect_equal(result$n[1], 5)
})

test_that("compare_two_groups runs t-test and Mann-Whitney", {
  df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 20),
    like_count = c(rnorm(20, mean = 100, sd = 20),
                   rnorm(20, mean = 120, sd = 25))
  )

  result <- compare_two_groups(df, "like_count", "platform")

  expect_equal(nrow(result), 1)
  expect_true("t_statistic" %in% names(result))
  expect_true("t_p_value" %in% names(result))
  expect_true("mann_whitney_W" %in% names(result))
  expect_true("mann_whitney_p" %in% names(result))
})

test_that("compare_multi_groups runs ANOVA and Kruskal-Wallis", {
  df <- dplyr::tibble(
    content_type = rep(c("educational", "testimonial", "promotional"), each = 10),
    like_count = c(rnorm(10, 50), rnorm(10, 100), rnorm(10, 75))
  )

  result <- compare_multi_groups(df, "like_count", "content_type")

  expect_equal(nrow(result), 1)
  expect_true("anova_F" %in% names(result))
  expect_true("kruskal_wallis_H" %in% names(result))
})

test_that("chi_square_test works for categorical data", {
  df <- dplyr::tibble(
    attitude = sample(c("positive", "negative", "neutral"), 50, replace = TRUE),
    platform = sample(c("tiktok", "instagram"), 50, replace = TRUE)
  )

  result <- chi_square_test(df, "attitude", "platform")

  expect_equal(nrow(result), 1)
  expect_true("chi_sq" %in% names(result))
  expect_true("p_value" %in% names(result))
})
