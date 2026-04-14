test_that("coding schema constants are defined", {
  expect_type(CREATOR_TYPES, "character")
  expect_true("healthcare_professional" %in% CREATOR_TYPES)

  expect_type(CONTENT_TYPES, "character")
  expect_true("educational" %in% CONTENT_TYPES)

  expect_type(ATTITUDES, "character")
  expect_equal(sort(ATTITUDES), sort(c("positive", "negative", "neutral", "mixed")))

  expect_type(VISUAL_ELEMENTS, "character")
  expect_true("face_to_camera" %in% VISUAL_ELEMENTS)

  expect_equal(MDISCERN_LEVELS, 1:5)
})

test_that("create_coding_template returns correct structure", {
  ids <- c("v1", "v2", "v3")
  template <- create_coding_template(ids, "test_coder")

  expect_s3_class(template, "tbl_df")
  expect_equal(nrow(template), 3)
  expect_equal(template$video_id, ids)
  expect_equal(unique(template$coder_id), "test_coder")
  expect_true(all(is.na(template$creator_type)))
  expect_true(all(is.na(template$mdiscern_score)))
})

test_that("validate_coding passes for valid data", {
  ids <- c("v1")
  template <- create_coding_template(ids)
  expect_true(validate_coding(template))
})

test_that("validate_coding fails for missing columns", {
  df <- data.frame(x = 1)
  expect_error(validate_coding(df))
})

test_that("validate_coding rejects invalid creator_type", {
  df <- dplyr::tibble(
    video_id = "v1", coder_id = "c1",
    creator_type = "invalid_type",
    content_type = "educational",
    attitude = "positive",
    mdiscern_score = 3L
  )
  expect_error(validate_coding(df))
})

test_that("validate_coding rejects invalid attitude", {
  df <- dplyr::tibble(
    video_id = "v1", coder_id = "c1",
    creator_type = "patient",
    content_type = "educational",
    attitude = "happy",
    mdiscern_score = 3L
  )
  expect_error(validate_coding(df))
})

test_that("validate_coding rejects out-of-range mDISCERN", {
  df <- dplyr::tibble(
    video_id = "v1", coder_id = "c1",
    creator_type = "patient",
    content_type = "educational",
    attitude = "positive",
    mdiscern_score = 99L
  )
  expect_error(validate_coding(df))
})

test_that("validate_coding passes with valid non-NA values", {
  df <- dplyr::tibble(
    video_id = "v1", coder_id = "c1",
    creator_type = "healthcare_professional",
    content_type = "testimonial",
    attitude = "mixed",
    mdiscern_score = 4L
  )
  expect_true(validate_coding(df))
})

test_that("create_coding_template has factor levels", {
  template <- create_coding_template("v1")
  expect_s3_class(template$creator_type, "factor")
  expect_equal(levels(template$creator_type), CREATOR_TYPES)
  expect_s3_class(template$attitude, "factor")
  expect_equal(levels(template$attitude), ATTITUDES)
})

test_that("PLATFORMS constant is defined correctly", {
  expect_equal(PLATFORMS, c("tiktok", "instagram"))
  expect_type(PLATFORMS, "character")
  expect_length(PLATFORMS, 2)
})
