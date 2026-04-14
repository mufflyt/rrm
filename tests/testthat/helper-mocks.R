# Shared mock data fixtures -- auto-loaded by testthat before every test file

#' Create a mock coding data frame for intercoder/stats tests
#'
#' @param n_videos Number of videos per coder
#' @param n_coders Number of coders
#' @return A tibble matching the coding template structure
make_coding_df <- function(n_videos = 10, n_coders = 2) {
  coder_ids <- paste0("coder_", seq_len(n_coders))
  rows <- list()
  set.seed(42)
  for (cid in coder_ids) {
    rows <- c(rows, list(dplyr::tibble(
      video_id       = paste0("v", seq_len(n_videos)),
      coder_id       = cid,
      platform       = rep(c("tiktok", "instagram"), length.out = n_videos),
      creator_type   = sample(CREATOR_TYPES, n_videos, replace = TRUE),
      content_type   = sample(CONTENT_TYPES, n_videos, replace = TRUE),
      attitude       = sample(ATTITUDES, n_videos, replace = TRUE),
      mdiscern_score = sample(1:5, n_videos, replace = TRUE)
    )))
  }
  dplyr::bind_rows(rows)
}

#' Create a mock videos data frame with engagement metrics
#'
#' @param n Number of videos
#' @return A tibble with video data
make_videos_df <- function(n = 20) {
  set.seed(42)
  dplyr::tibble(
    id            = paste0("v", seq_len(n)),
    platform      = rep(c("tiktok", "instagram"), length.out = n),
    create_time   = seq(as.POSIXct("2024-01-01"), as.POSIXct("2024-06-01"),
                        length.out = n),
    view_count    = as.integer(runif(n, 100, 10000)),
    like_count    = as.integer(runif(n, 10, 1000)),
    comment_count = as.integer(runif(n, 1, 200)),
    share_count   = as.integer(runif(n, 0, 100)),
    engagement    = as.integer(runif(n, 50, 5000)),
    mean_vader    = rnorm(n, 0.1, 0.3),
    attitude      = sample(ATTITUDES, n, replace = TRUE),
    content_type  = sample(CONTENT_TYPES, n, replace = TRUE)
  )
}

#' Create a mock comments data frame with sentiment scores
#'
#' @param n Number of comments
#' @return A tibble with comment data
make_comments_df <- function(n = 30) {
  set.seed(42)
  dplyr::tibble(
    comment_id       = paste0("c", seq_len(n)),
    video_id         = paste0("v", sample(1:10, n, replace = TRUE)),
    platform         = rep(c("tiktok", "instagram"), length.out = n),
    text             = paste("Sample comment", seq_len(n)),
    text_clean       = paste("sample comment", seq_len(n)),
    vader_compound   = rnorm(n, 0, 0.5),
    vader_label      = sample(c("positive", "negative", "neutral"), n, replace = TRUE),
    sentimentr_score = rnorm(n, 0, 0.3),
    sentimentr_label = sample(c("positive", "negative", "neutral"), n, replace = TRUE)
  )
}
