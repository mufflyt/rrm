# Helper: temporarily replace a function in the global env
mock_global <- function(name, mock_fn, envir = .GlobalEnv) {
  orig <- get(name, envir = envir)
  assign(name, mock_fn, envir = envir)
  withr::defer(assign(name, orig, envir = envir), envir = parent.frame())
}

test_that("collect_all_comments returns empty tibble for empty input", {
  df <- dplyr::tibble(id = character(), platform = character())
  result <- collect_all_comments(df)
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})

test_that("collect_all_comments dispatches to tiktok collector", {
  videos <- dplyr::tibble(
    id = c("t1", "t2"),
    platform = c("tiktok", "tiktok")
  )

  mock_comments <- dplyr::tibble(
    comment_id = c("c1", "c2"),
    video_id   = c("t1", "t1"),
    text       = c("great video", "love this")
  )

  mock_global("collect_tiktok_comments", function(video_id, ...) {
    if (video_id == "t1") mock_comments else dplyr::tibble(
      comment_id = "c3", video_id = "t2", text = "nice"
    )
  })
  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_true(nrow(result) > 0)
    expect_true("text_clean" %in% names(result))
  })
})

test_that("collect_all_comments dispatches to instagram collector", {
  videos <- dplyr::tibble(
    id = "i1",
    platform = "instagram"
  )

  mock_comments <- dplyr::tibble(
    comment_id = "ic1",
    video_id   = "i1",
    text       = "beautiful post"
  )

  mock_global("collect_instagram_comments", function(...) mock_comments)
  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_true(nrow(result) > 0)
    expect_true("text_clean" %in% names(result))
  })
})

test_that("collect_all_comments handles unknown platform gracefully", {
  videos <- dplyr::tibble(id = "x1", platform = "youtube")

  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_s3_class(result, "tbl_df")
    expect_equal(nrow(result), 0)
  })
})

test_that("collect_all_comments is resilient when one video fails", {
  videos <- dplyr::tibble(
    id = c("ok1", "fail1"),
    platform = c("tiktok", "tiktok")
  )

  mock_global("collect_tiktok_comments", function(video_id, ...) {
    if (video_id == "fail1") stop("API error")
    dplyr::tibble(comment_id = "c1", video_id = "ok1", text = "works")
  })
  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_equal(nrow(result), 1)
    expect_equal(result$video_id[1], "ok1")
  })
})

test_that("collect_all_comments adds text_clean via normalize_text", {
  videos <- dplyr::tibble(id = "v1", platform = "tiktok")

  mock_global("collect_tiktok_comments", function(...) dplyr::tibble(
    comment_id = "c1", video_id = "v1",
    text = "Check https://example.com @user #tag"
  ))
  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_equal(result$text_clean[1], "check")
  })
})

test_that("collect_all_comments returns empty tibble when all collectors fail", {
  videos <- dplyr::tibble(
    id = c("f1", "f2"),
    platform = c("tiktok", "instagram")
  )

  mock_global("collect_tiktok_comments", function(...) stop("fail"))
  mock_global("collect_instagram_comments", function(...) stop("fail"))
  mock_global("save_csv", function(...) invisible(NULL))

  withr::with_envvar(c(DATA_DIR = tempdir()), {
    result <- collect_all_comments(videos)
    expect_s3_class(result, "tbl_df")
    expect_equal(nrow(result), 0)
  })
})
