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
