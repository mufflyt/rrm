test_that("cohens_kappa computes for two coders", {
  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:10), 2),
    coder_id = rep(c("coder_1", "coder_2"), each = 10),
    attitude = c(
      # coder 1: mostly positive
      "positive", "positive", "negative", "neutral", "positive",
      "positive", "negative", "positive", "neutral", "positive",
      # coder 2: mostly agrees
      "positive", "positive", "negative", "neutral", "positive",
      "positive", "positive", "positive", "neutral", "positive"
    )
  )

  result <- cohens_kappa(coding_df, "attitude")

  expect_true(!is.na(result$kappa))
  expect_true(result$kappa > 0)
  expect_true(result$n_subjects == 10)
  expect_true(result$interpretation %in%
    c("poor", "slight", "fair", "moderate", "substantial", "almost perfect"))
})

test_that("cohens_kappa handles all-NA data", {
  coding_df <- dplyr::tibble(
    video_id = rep(c("v1", "v2"), 2),
    coder_id = rep(c("c1", "c2"), each = 2),
    attitude = NA_character_
  )

  result <- cohens_kappa(coding_df, "attitude")
  expect_true(is.na(result$kappa))
})

test_that("create and validate coding template", {
  template <- create_coding_template(c("v1", "v2", "v3"), "test")
  expect_equal(nrow(template), 3)
  expect_true(validate_coding(template))
})

test_that("cohens_kappa returns perfect agreement for identical coders", {
  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:5), 2),
    coder_id = rep(c("c1", "c2"), each = 5),
    attitude = rep(c("positive", "negative", "neutral", "positive", "negative"), 2)
  )

  result <- cohens_kappa(coding_df, "attitude")
  expect_equal(result$kappa, 1)
  expect_equal(result$interpretation, "almost perfect")
})

test_that("cohens_kappa handles partial NA with variation", {
  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:6), 2),
    coder_id = rep(c("c1", "c2"), each = 6),
    attitude = c("positive", NA, "neutral", "positive", "negative", "neutral",
                 "positive", "negative", NA, "positive", "negative", "positive")
  )

  result <- cohens_kappa(coding_df, "attitude")
  # v1, v4, v5, v6 overlap (both non-NA) -> n_subjects = 4
  expect_equal(result$n_subjects, 4)
  expect_true(is.numeric(result$kappa))
})

test_that("cohens_kappa errors on wrong coder count", {
  coding_df <- dplyr::tibble(
    video_id = paste0("v", 1:3),
    coder_id = c("c1", "c2", "c3"),
    attitude = c("positive", "negative", "neutral")
  )

  expect_error(cohens_kappa(coding_df, "attitude"))
})

test_that("krippendorff_alpha returns expected structure", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:5), 2),
    coder_id = rep(c("c1", "c2"), each = 5),
    attitude = rep(c("positive", "negative", "neutral", "mixed", "positive"), 2)
  )

  result <- krippendorff_alpha(coding_df, "attitude", level = "nominal")
  expect_true(is.numeric(result$alpha))
  expect_equal(result$n_coders, 2)
  expect_equal(result$n_items, 5)
  expect_equal(result$level, "nominal")
  expect_true(result$interpretation %in%
    c("unacceptable", "tentative", "acceptable", "insufficient data"))
})

test_that("krippendorff_alpha detects disagreement", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:5), 2),
    coder_id = rep(c("c1", "c2"), each = 5),
    attitude = c("positive", "negative", "neutral", "mixed", "positive",
                 "negative", "positive", "mixed", "neutral", "negative")
  )

  result <- krippendorff_alpha(coding_df, "attitude", level = "nominal")
  expect_true(is.numeric(result$alpha))
  expect_true(result$alpha < 1)
})

test_that("krippendorff_alpha handles all-NA gracefully", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- dplyr::tibble(
    video_id = rep(c("v1", "v2"), 2),
    coder_id = rep(c("c1", "c2"), each = 2),
    attitude = NA_character_
  )

  result <- krippendorff_alpha(coding_df, "attitude")
  expect_true(is.na(result$alpha) || is.nan(result$alpha))
  expect_equal(result$interpretation, "insufficient data")
})

test_that("krippendorff_alpha works with 3 coders", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:4), 3),
    coder_id = rep(c("c1", "c2", "c3"), each = 4),
    attitude = rep(c("positive", "negative", "neutral", "positive"), 3)
  )

  result <- krippendorff_alpha(coding_df, "attitude", level = "nominal")
  expect_equal(result$n_coders, 3)
  expect_true(is.numeric(result$alpha))
})

test_that("krippendorff_alpha supports ordinal level", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- dplyr::tibble(
    video_id = rep(paste0("v", 1:5), 2),
    coder_id = rep(c("c1", "c2"), each = 5),
    mdiscern_score = c(1, 2, 3, 4, 5,
                       1, 2, 3, 4, 5)
  )

  result <- krippendorff_alpha(coding_df, "mdiscern_score", level = "ordinal")
  expect_equal(result$level, "ordinal")
  expect_true(is.numeric(result$alpha))
})

test_that("run_intercoder_reliability returns correct tibble structure", {
  skip_if_not_installed("krippendorffsalpha")

  coding_df <- make_coding_df(n_videos = 8, n_coders = 2)

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- run_intercoder_reliability(coding_df)
  })

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 4)
  expect_true(all(c("variable", "cohens_kappa", "kripp_alpha",
                     "kappa_interpretation", "alpha_interpretation",
                     "n_items") %in% names(result)))
  expect_equal(sort(result$variable),
               sort(c("creator_type", "content_type", "attitude", "mdiscern_score")))
})
