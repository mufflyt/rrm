test_that("export_csv writes file", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    df <- dplyr::tibble(a = 1:3, b = c("x", "y", "z"))
    path <- export_csv(df, "test_export.csv")

    expect_true(file.exists(path))
    result <- readr::read_csv(path, show_col_types = FALSE)
    expect_equal(nrow(result), 3)
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_excel creates multi-sheet workbook", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    results <- list(
      Sheet1 = dplyr::tibble(a = 1:3),
      Sheet2 = dplyr::tibble(b = 4:6)
    )

    path <- export_excel(results, "test_workbook.xlsx")
    expect_true(file.exists(path))

    sheets <- openxlsx::getSheetNames(path)
    expect_equal(length(sheets), 2)
    expect_true("Sheet1" %in% sheets)
    expect_true("Sheet2" %in% sheets)
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_all_results returns NULL when all inputs are NULL", {
  result <- export_all_results()
  expect_null(result)
})

test_that("export_all_results handles mixed NULL and data", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    videos <- dplyr::tibble(id = "v1", platform = "tiktok", like_count = 100)
    result <- export_all_results(videos_df = videos, comments_df = NULL)
    expect_true(file.exists(result))

    sheets <- openxlsx::getSheetNames(result)
    expect_true("Videos" %in% sheets)
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_all_results includes stats sheets", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    stats <- list(
      descriptive = dplyr::tibble(variable = "x", mean = 5),
      comparison  = dplyr::tibble(variable = "y", p = 0.05)
    )
    result <- export_all_results(stats_results = stats)
    expect_true(file.exists(result))

    sheets <- openxlsx::getSheetNames(result)
    expect_true("descriptive" %in% sheets)
    expect_true("comparison" %in% sheets)
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_all_results skips empty data frames", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    videos <- dplyr::tibble(id = "v1", platform = "tiktok")
    empty <- dplyr::tibble()

    result <- export_all_results(videos_df = videos, comments_df = empty)
    expect_true(file.exists(result))

    sheets <- openxlsx::getSheetNames(result)
    expect_true("Videos" %in% sheets)
    expect_false("Comments" %in% sheets)
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_excel truncates long sheet names", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    long_name <- paste(rep("a", 40), collapse = "")
    results <- list()
    results[[long_name]] <- dplyr::tibble(x = 1:3)

    path <- export_excel(results, "long_name_test.xlsx")
    sheets <- openxlsx::getSheetNames(path)
    expect_true(all(nchar(sheets) <= 31))
  })

  unlink(tmp_dir, recursive = TRUE)
})

test_that("export_excel skips non-data-frame entries", {
  skip_if_not_installed("openxlsx")

  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)

  withr::with_envvar(c(DATA_DIR = tmp_dir), {
    results <- list(
      valid = dplyr::tibble(a = 1:3),
      invalid = "not a data frame",
      also_invalid = 42
    )

    path <- export_excel(results, "skip_test.xlsx")
    sheets <- openxlsx::getSheetNames(path)
    expect_equal(length(sheets), 1)
    expect_equal(sheets, "valid")
  })

  unlink(tmp_dir, recursive = TRUE)
})
