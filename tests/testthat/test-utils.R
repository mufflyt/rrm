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

test_that("save_rds roundtrips data correctly", {
  tmp <- tempfile(fileext = ".rds")
  df <- dplyr::tibble(x = 1:5, y = letters[1:5])
  save_rds(df, tmp)

  expect_true(file.exists(tmp))
  result <- readRDS(tmp)
  expect_equal(result, df)
  unlink(tmp)
})

test_that("save_rds creates parent directories", {
  tmp <- file.path(tempdir(), "deep", "nested", "dir", "data.rds")
  df <- dplyr::tibble(a = 1)
  save_rds(df, tmp)

  expect_true(file.exists(tmp))
  unlink(file.path(tempdir(), "deep"), recursive = TRUE)
})

test_that("log_msg suppresses INFO at WARN threshold", {
  withr::with_envvar(c(LOG_LEVEL = "WARN"), {
    expect_no_message(log_msg("should be suppressed", "INFO"))
  })
})

test_that("log_msg shows WARN at WARN threshold", {
  withr::with_envvar(c(LOG_LEVEL = "WARN"), {
    expect_message(log_msg("visible warning", "WARN"), "visible warning")
  })
})

test_that("log_msg shows DEBUG at DEBUG threshold", {
  withr::with_envvar(c(LOG_LEVEL = "DEBUG"), {
    expect_message(log_msg("debug msg", "DEBUG"), "debug msg")
  })
})

test_that("normalize_text handles empty string", {
  expect_equal(normalize_text(""), "")
})

test_that("normalize_text handles NA", {
  result <- normalize_text(NA_character_)
  expect_true(is.na(result))
})

test_that("normalize_text handles emoji/unicode", {
  result <- normalize_text("Great video! \U0001f600")
  expect_type(result, "character")
  expect_true(nchar(result) > 0)
})

test_that("normalize_text handles vector input", {
  input <- c("Hello @user", "Check https://foo.com", "#tag stuff")
  result <- normalize_text(input)
  expect_length(result, 3)
  expect_equal(result[1], "hello")
  expect_equal(result[2], "check")
  expect_equal(result[3], "stuff")
})

test_that("deduplicate handles empty data frame", {
  df <- dplyr::tibble(id = character(), val = numeric())
  result <- deduplicate(df, "id")
  expect_equal(nrow(result), 0)
})

test_that("deduplicate keeps first occurrence", {
  df <- dplyr::tibble(id = c("a", "a", "b"), val = c(1, 2, 3))
  result <- deduplicate(df, "id")
  expect_equal(nrow(result), 2)
  # First "a" row should be kept (val = 1, not 2)
  expect_equal(result$val[result$id == "a"], 1)
})
