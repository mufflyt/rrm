test_that("run_vader_sentiment adds score columns", {
  skip_if_not_installed("syuzhet")

  df <- dplyr::tibble(
    comment_id = c("1", "2", "3"),
    text_clean = c(
      "this is amazing and wonderful",
      "this is terrible and horrible",
      "the sky is blue"
    )
  )

  result <- run_vader_sentiment(df)

  expect_true("vader_compound" %in% names(result))
  expect_true("vader_label" %in% names(result))
  expect_equal(nrow(result), 3)

  # Positive text should have positive compound
  expect_gt(result$vader_compound[1], 0)
  # Negative text should have negative compound
  expect_lt(result$vader_compound[2], 0)
})

test_that("run_sentimentr adds score columns", {
  skip_if_not_installed("sentimentr")

  df <- dplyr::tibble(
    comment_id = c("1", "2"),
    text_clean = c("i love this so much", "i hate this completely")
  )

  result <- run_sentimentr(df)

  expect_true("sentimentr_score" %in% names(result))
  expect_true("sentimentr_label" %in% names(result))
})

test_that("run_sentiment_analysis handles empty data frame", {
  df <- dplyr::tibble(text_clean = character(0))
  result <- run_sentiment_analysis(df)
  expect_equal(nrow(result), 0)
})

test_that("aggregate_sentiment_by_video groups correctly", {
  df <- dplyr::tibble(
    video_id = c("v1", "v1", "v2"),
    platform = c("tiktok", "tiktok", "instagram"),
    vader_compound = c(0.5, 0.3, -0.2),
    sentimentr_score = c(0.4, 0.2, -0.1),
    vader_label = c("positive", "positive", "negative"),
    sentimentr_label = c("positive", "positive", "negative")
  )

  result <- aggregate_sentiment_by_video(df)
  expect_equal(nrow(result), 2)
  expect_true("mean_vader" %in% names(result))
  expect_equal(result$n_comments[result$video_id == "v1"], 2)
})

test_that("run_vader_sentiment handles NA text_clean", {
  skip_if_not_installed("syuzhet")

  df <- dplyr::tibble(
    comment_id = c("1", "2"),
    text_clean = c("great video", NA_character_)
  )

  result <- run_vader_sentiment(df)
  expect_equal(nrow(result), 2)
  expect_true("vader_compound" %in% names(result))
})

test_that("run_vader_sentiment returns empty df for empty input", {
  skip_if_not_installed("syuzhet")

  df <- dplyr::tibble(comment_id = character(), text_clean = character())
  result <- run_vader_sentiment(df)
  expect_equal(nrow(result), 0)
})

test_that("run_sentimentr returns empty df for empty input", {
  skip_if_not_installed("sentimentr")

  df <- dplyr::tibble(comment_id = character(), text_clean = character())
  result <- run_sentimentr(df)
  expect_equal(nrow(result), 0)
})

test_that("run_sentiment_analysis adds agreement flag", {
  skip_if_not_installed("syuzhet")
  skip_if_not_installed("sentimentr")

  df <- dplyr::tibble(
    comment_id = c("1", "2", "3"),
    text_clean = c("i love this so much", "terrible awful bad", "the weather is nice")
  )

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- run_sentiment_analysis(df)
  })

  expect_true("sentiment_agree" %in% names(result))
  expect_type(result$sentiment_agree, "logical")
})

test_that("aggregate_sentiment_by_video handles single comment", {
  df <- dplyr::tibble(
    video_id = "v1",
    platform = "tiktok",
    vader_compound = 0.5,
    sentimentr_score = 0.4,
    vader_label = "positive",
    sentimentr_label = "positive"
  )

  result <- aggregate_sentiment_by_video(df)
  expect_equal(nrow(result), 1)
  expect_equal(result$n_comments, 1)
  expect_equal(result$mean_vader, 0.5)
})

test_that("aggregate_sentiment_by_video handles all-NA sentiment", {
  df <- dplyr::tibble(
    video_id = c("v1", "v1"),
    platform = c("tiktok", "tiktok"),
    vader_compound = c(NA_real_, NA_real_),
    sentimentr_score = c(NA_real_, NA_real_),
    vader_label = c(NA_character_, NA_character_),
    sentimentr_label = c(NA_character_, NA_character_)
  )

  result <- aggregate_sentiment_by_video(df)
  expect_equal(nrow(result), 1)
  expect_true(is.nan(result$mean_vader) || is.na(result$mean_vader))
})
