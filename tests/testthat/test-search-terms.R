test_that("HASHTAGS is a character vector", {
  expect_type(HASHTAGS, "character")
  expect_true(length(HASHTAGS) > 0)
  expect_true("NaProTechnology" %in% HASHTAGS)
  expect_true("RRM" %in% HASHTAGS)
})

test_that("KEYWORDS is a character vector", {
  expect_type(KEYWORDS, "character")
  expect_true(length(KEYWORDS) > 0)
})

test_that("DATE_START is before DATE_END", {
  expect_true(DATE_START < DATE_END)
})

test_that("chunk_date_range splits correctly", {
  start <- as.Date("2024-01-01")
  end <- as.Date("2024-03-15")

  chunks <- chunk_date_range(start, end, max_days = 30)
  expect_true(length(chunks) >= 3)

  # First chunk starts at start
  expect_equal(chunks[[1]][1], start)

  # Last chunk ends at end
  expect_equal(chunks[[length(chunks)]][2], end)

  # No gaps
  for (i in seq_along(chunks)[-1]) {
    expect_equal(chunks[[i]][1], chunks[[i - 1]][2])
  }
})

test_that("chunk_date_range handles single-day range", {
  start <- as.Date("2024-01-01")
  end <- as.Date("2024-01-02")
  chunks <- chunk_date_range(start, end, max_days = 30)
  expect_length(chunks, 1)
})
