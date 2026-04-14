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

test_that("logistic_regression_attitude with single predictor", {
  skip_if_not_installed("broom")

  set.seed(42)
  df <- dplyr::tibble(
    attitude = sample(c("positive", "negative", "neutral"), 60, replace = TRUE),
    like_count = rnorm(60, 100, 30)
  )

  result <- logistic_regression_attitude(df, "like_count")

  expect_type(result, "list")
  expect_true("model" %in% names(result))
  expect_true("summary" %in% names(result))
  expect_s3_class(result$model, "glm")
  expect_s3_class(result$summary, "tbl_df")
  expect_true("estimate" %in% names(result$summary))
})

test_that("logistic_regression_attitude with multiple predictors", {
  skip_if_not_installed("broom")

  set.seed(42)
  df <- dplyr::tibble(
    attitude = sample(c("positive", "negative"), 40, replace = TRUE),
    like_count = rnorm(40, 100, 30),
    comment_count = rnorm(40, 20, 10)
  )

  result <- logistic_regression_attitude(df, c("like_count", "comment_count"))

  expect_s3_class(result$model, "glm")
  # Summary should have rows for intercept + 2 predictors
  expect_equal(nrow(result$summary), 3)
})

test_that("descriptive_stats handles all-NA column", {
  df <- dplyr::tibble(x = c(NA_real_, NA_real_, NA_real_))
  result <- suppressWarnings(descriptive_stats(df, "x"))

  expect_equal(nrow(result), 1)
  expect_equal(result$n, 0)
})

test_that("descriptive_stats handles single value", {
  df <- dplyr::tibble(x = c(5))
  result <- descriptive_stats(df, "x")

  expect_equal(result$mean, 5)
  expect_equal(result$median, 5)
  expect_equal(result$n, 1)
})

test_that("compare_two_groups errors on wrong group count", {
  df <- dplyr::tibble(
    platform = c("tiktok", "instagram", "youtube"),
    value = c(1, 2, 3)
  )

  expect_error(compare_two_groups(df, "value", "platform"))
})

test_that("compare_two_groups handles NA values", {
  df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 10),
    value = c(1:5, NA, NA, 8:10, 11:15, NA, NA, 18:20)
  )

  result <- compare_two_groups(df, "value", "platform")
  expect_equal(nrow(result), 1)
  # NAs should have been removed, n_1 and n_2 should be < 10
  expect_true(result$n_1 < 10)
  expect_true(result$n_2 < 10)
})

test_that("run_full_statistics returns list of results", {
  videos_df <- make_videos_df(20)
  comments_df <- make_comments_df(30)

  result <- run_full_statistics(videos_df, comments_df)

  expect_type(result, "list")
  expect_true("descriptive_engagement" %in% names(result))
  expect_s3_class(result$descriptive_engagement, "tbl_df")
})

test_that("run_full_statistics handles missing columns gracefully", {
  # A minimal videos_df without sentiment or engagement
  videos_df <- dplyr::tibble(
    id = c("v1", "v2"),
    platform = c("tiktok", "instagram")
  )
  comments_df <- dplyr::tibble()

  result <- run_full_statistics(videos_df, comments_df)
  expect_type(result, "list")
  # No engagement vars → no descriptive_engagement key
  expect_null(result$descriptive_engagement)
})

test_that("chi_square_test works for small contingency table", {
  df <- dplyr::tibble(
    var1 = c("a", "a", "b", "b"),
    var2 = c("x", "y", "x", "y")
  )

  result <- chi_square_test(df, "var1", "var2")
  expect_equal(result$n_obs, 4)
  expect_true("p_value" %in% names(result))
})
