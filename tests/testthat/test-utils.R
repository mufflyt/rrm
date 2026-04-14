test_that("normalize_text cleans text properly", {
  expect_equal(normalize_text("Hello World"), "hello world")
  expect_equal(normalize_text("Check https://example.com out"), "check out")
  expect_equal(normalize_text("Hey @user #tag"), "hey")
  expect_equal(normalize_text("  extra   spaces  "), "extra spaces")
})

test_that("deduplicate removes duplicates", {
  df <- dplyr::tibble(id = c("a", "b", "a", "c"), val = 1:4)
  result <- deduplicate(df, "id")
  expect_equal(nrow(result), 3)
  expect_equal(sort(result$id), c("a", "b", "c"))
})

test_that("save_json and read_json roundtrip", {
  tmp <- tempfile(fileext = ".json")
  data <- list(name = "test", values = c(1, 2, 3))
  save_json(data, tmp)
  expect_true(file.exists(tmp))

  result <- read_json(tmp)
  expect_equal(result$name, "test")
  expect_equal(result$values, c(1, 2, 3))
  unlink(tmp)
})

test_that("save_csv writes correct file", {
  tmp <- tempfile(fileext = ".csv")
  df <- dplyr::tibble(a = 1:3, b = c("x", "y", "z"))
  save_csv(df, tmp)

  expect_true(file.exists(tmp))
  result <- readr::read_csv(tmp, show_col_types = FALSE)
  expect_equal(nrow(result), 3)
  expect_equal(names(result), c("a", "b"))
  unlink(tmp)
})
