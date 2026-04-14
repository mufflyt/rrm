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
