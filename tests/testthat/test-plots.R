test_that("plot_engagement_boxplot returns ggplot", {
  df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 10),
    like_count = rnorm(20, 100, 20)
  )

  p <- plot_engagement_boxplot(df, "like_count")
  expect_s3_class(p, "ggplot")
})

test_that("plot_sentiment_violin returns ggplot", {
  df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 10),
    vader_compound = rnorm(20, 0, 0.5)
  )

  p <- plot_sentiment_violin(df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_timeline returns ggplot", {
  df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 10),
    create_time = seq(
      as.POSIXct("2024-01-01"),
      as.POSIXct("2024-10-01"),
      length.out = 20
    )
  )

  p <- plot_timeline(df)
  expect_s3_class(p, "ggplot")
})

test_that("theme_rrm returns a theme", {
  th <- theme_rrm()
  expect_s3_class(th, "theme")
})

test_that("plot_content_type_bar returns ggplot", {
  coding_df <- dplyr::tibble(
    content_type = sample(CONTENT_TYPES, 20, replace = TRUE),
    platform = rep(c("tiktok", "instagram"), each = 10)
  )

  p <- plot_content_type_bar(coding_df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_attitude_stacked returns ggplot", {
  coding_df <- dplyr::tibble(
    platform = rep(c("tiktok", "instagram"), each = 10),
    attitude = sample(ATTITUDES, 20, replace = TRUE)
  )

  p <- plot_attitude_stacked(coding_df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_mdiscern_heatmap returns ggplot", {
  coding_df <- dplyr::tibble(
    content_type = sample(CONTENT_TYPES, 20, replace = TRUE),
    platform = rep(c("tiktok", "instagram"), each = 10),
    mdiscern_score = sample(1:5, 20, replace = TRUE)
  )

  p <- plot_mdiscern_heatmap(coding_df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_engagement_sentiment returns ggplot", {
  df <- dplyr::tibble(
    mean_vader = rnorm(20, 0, 0.5),
    engagement = runif(20, 100, 5000),
    platform = rep(c("tiktok", "instagram"), each = 10)
  )

  p <- plot_engagement_sentiment(df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_forest returns ggplot and excludes intercept", {
  skip_if_not_installed("broom")

  model_summary <- dplyr::tibble(
    term     = c("(Intercept)", "like_count", "comment_count"),
    estimate = c(0.5, 1.5, 2.0),
    conf.low = c(0.2, 1.1, 1.3),
    conf.high = c(1.0, 2.0, 3.0)
  )

  p <- plot_forest(model_summary)
  expect_s3_class(p, "ggplot")

  # Build the plot and verify intercept is excluded
  built <- ggplot2::ggplot_build(p)
  # The data layer should have 2 rows (no intercept)
  expect_equal(nrow(built$data[[2]]), 2)
})

test_that("save_plot writes file to disk", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    p <- ggplot2::ggplot(data.frame(x = 1:5, y = 1:5),
                         ggplot2::aes(x, y)) +
      ggplot2::geom_point()

    path <- save_plot(p, "test_plot.png", width = 4, height = 3, dpi = 72)
    expect_true(file.exists(path))
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("plot_engagement_boxplot works with single platform", {
  df <- dplyr::tibble(
    platform = rep("tiktok", 10),
    like_count = rnorm(10, 100, 20)
  )

  p <- plot_engagement_boxplot(df, "like_count")
  expect_s3_class(p, "ggplot")
})
