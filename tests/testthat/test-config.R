test_that("data_path creates directories", {
  withr::with_envvar(c(DATA_DIR = tempdir()), {
    path <- data_path("test_subdir", "test.csv")
    expect_true(dir.exists(dirname(path)))
  })
})

test_that("ensure_data_dirs creates all directories", {
  tmp <- tempfile()
  withr::with_envvar(c(DATA_DIR = tmp), {
    ensure_data_dirs()
    expect_true(dir.exists(file.path(tmp, "raw", "tiktok")))
    expect_true(dir.exists(file.path(tmp, "raw", "instagram")))
    expect_true(dir.exists(file.path(tmp, "processed")))
    expect_true(dir.exists(file.path(tmp, "coded")))
    expect_true(dir.exists(file.path(tmp, "exports")))
  })
  unlink(tmp, recursive = TRUE)
})

test_that("get_config returns default for missing key", {
  expect_equal(get_config("NONEXISTENT_KEY_12345", "fallback"), "fallback")
})
