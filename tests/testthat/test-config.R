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

test_that("get_config warns on missing key with no default", {
  expect_warning(
    get_config("TOTALLY_MISSING_KEY_999"),
    "not set"
  )
})

test_that("get_config returns env var when set", {
  withr::with_envvar(c(MY_TEST_CONFIG_KEY = "hello_world"), {
    result <- get_config("MY_TEST_CONFIG_KEY")
    expect_equal(result, "hello_world")
  })
})

test_that("data_dir returns custom value from env", {
  withr::with_envvar(c(DATA_DIR = "/custom/path"), {
    expect_equal(data_dir(), "/custom/path")
  })
})

test_that("data_dir returns 'data' by default", {
  withr::with_envvar(c(DATA_DIR = NA), {
    expect_equal(data_dir(), "data")
  })
})

test_that("log_level returns INFO by default", {
  withr::with_envvar(c(LOG_LEVEL = NA), {
    expect_equal(log_level(), "INFO")
  })
})

test_that("log_level returns custom level from env", {
  withr::with_envvar(c(LOG_LEVEL = "debug"), {
    expect_equal(log_level(), "DEBUG")
  })
})

test_that("MAX_VIDEOS_PER_PLATFORM is defined", {
  expect_equal(MAX_VIDEOS_PER_PLATFORM, 100L)
  expect_type(MAX_VIDEOS_PER_PLATFORM, "integer")
})

test_that("MAX_COMMENTS_PER_VIDEO is defined", {
  expect_equal(MAX_COMMENTS_PER_VIDEO, 20L)
  expect_type(MAX_COMMENTS_PER_VIDEO, "integer")
})
