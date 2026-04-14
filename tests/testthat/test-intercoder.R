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
