#' @title Unified Comment Collection Pipeline
#' @description Collect comments across platforms with a common schema.

#' Collect comments for all videos in a data frame
#'
#' Iterates over a video data frame (as returned by collect_tiktok_videos or
#' collect_instagram_posts) and collects comments for each video.
#'
#' @param videos_df A tibble with columns: id, platform
#' @param max_comments_per_video Maximum comments per video (default 20)
#' @return A tibble of all comments with normalized schema
collect_all_comments <- function(
    videos_df,
    max_comments_per_video = MAX_COMMENTS_PER_VIDEO
) {
  if (nrow(videos_df) == 0) {
    log_msg("No videos to collect comments for", "WARN")
    return(dplyr::tibble())
  }

  log_msg(glue::glue("Collecting comments for {nrow(videos_df)} videos"))

  all_comments <- list()

  for (i in seq_len(nrow(videos_df))) {
    row <- videos_df[i, ]
    video_id <- row$id
    platform <- row$platform

    comments <- tryCatch({
      if (platform == "tiktok") {
        collect_tiktok_comments(video_id, max_comments_per_video)
      } else if (platform == "instagram") {
        collect_instagram_comments(video_id, max_comments_per_video)
      } else {
        log_msg(glue::glue("Unknown platform: {platform}"), "WARN")
        dplyr::tibble()
      }
    }, error = function(e) {
      log_msg(glue::glue("Failed to collect comments for {video_id}: {e$message}"), "ERROR")
      dplyr::tibble()
    })

    if (nrow(comments) > 0) {
      all_comments <- c(all_comments, list(comments))
    }

    # Progress log every 10 videos
    if (i %% 10 == 0) {
      log_msg(glue::glue("Progress: {i}/{nrow(videos_df)} videos processed"))
    }
  }

  if (length(all_comments) == 0) {
    log_msg("No comments collected", "WARN")
    return(dplyr::tibble())
  }

  df <- dplyr::bind_rows(all_comments)

  # Add normalized text column for analysis
  df <- df |>
    dplyr::mutate(text_clean = normalize_text(text))

  # Save
  save_csv(df, data_path("processed", "all_comments.csv"))
  log_msg(glue::glue("Collected {nrow(df)} total comments"))

  df
}
