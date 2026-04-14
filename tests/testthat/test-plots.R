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
