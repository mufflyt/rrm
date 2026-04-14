#' @title TikTok Data Collector
#' @description Collect videos and comments from TikTok Research API.

#' Search TikTok videos matching RRM search terms
#'
#' Queries the TikTok Research API v2 with OR conditions for hashtags/keywords.
#' Auto-chunks the date range into 30-day windows as required by the API.
#' Deduplicates results and returns top videos by engagement.
#'
#' @param hashtags Character vector of hashtags (default from search_terms.R)
#' @param keywords Character vector of keywords (default from search_terms.R)
#' @param start_date Start date (default from search_terms.R)
#' @param end_date End date (default from search_terms.R)
#' @param max_videos Maximum videos to return (default 100)
#' @return A tibble of video metadata
collect_tiktok_videos <- function(
    hashtags = HASHTAGS,
    keywords = KEYWORDS,
    start_date = DATE_START,
    end_date = DATE_END,
    max_videos = MAX_VIDEOS_PER_PLATFORM
) {
  ensure_data_dirs()
  log_msg("Starting TikTok video collection")

  date_chunks <- chunk_date_range(start_date, end_date)
  all_videos <- list()

  for (chunk in date_chunks) {
    chunk_start <- as.character(chunk[1])
    chunk_end <- as.character(chunk[2])
    log_msg(glue::glue("Querying TikTok: {chunk_start} to {chunk_end}"))

    # Build OR conditions for hashtags and keywords
    or_conditions <- list()
    for (h in hashtags) {
      or_conditions <- c(or_conditions, list(list(
        field_name = "hashtag_name",
        operation = "EQ",
        field_values = list(h)
      )))
    }
    for (k in keywords) {
      or_conditions <- c(or_conditions, list(list(
        field_name = "keyword",
        operation = "EQ",
        field_values = list(k)
      )))
    }

    query_body <- list(
      query = list(or = or_conditions),
      start_date = chunk_start,
      end_date = chunk_end,
      max_count = 100L,
      fields = c(
        "id", "video_description", "create_time", "region_code",
        "share_count", "view_count", "like_count", "comment_count",
        "music_id", "hashtag_names", "username", "effect_ids",
        "playlist_id", "voice_to_text"
      )
    )

    # Paginate through results
    has_more <- TRUE
    cursor <- 0L
    search_id <- NULL

    while (has_more) {
      body <- query_body
      body$cursor <- cursor
      if (!is.null(search_id)) body$search_id <- search_id

      resp <- tryCatch({
        tiktok_request("/research/video/query/") |>
          httr2::req_body_json(body) |>
          httr2::req_perform()
      }, error = function(e) {
        log_msg(glue::glue("TikTok API error: {e$message}"), "ERROR")
        return(NULL)
      })

      if (is.null(resp)) break

      data <- httr2::resp_body_json(resp)

      if (length(data$data$videos) > 0) {
        all_videos <- c(all_videos, data$data$videos)
      }

      has_more <- isTRUE(data$data$has_more)
      cursor <- data$data$cursor %||% (cursor + 100L)
      search_id <- data$data$search_id
    }
  }

  if (length(all_videos) == 0) {
    log_msg("No TikTok videos found", "WARN")
    return(dplyr::tibble())
  }

  # Convert to data frame
  df <- dplyr::bind_rows(lapply(all_videos, function(v) {
    dplyr::tibble(
      id                = v$id %||% NA_character_,
      platform          = "tiktok",
      username          = v$username %||% NA_character_,
      description       = v$video_description %||% NA_character_,
      create_time       = as.POSIXct(v$create_time %||% NA, origin = "1970-01-01"),
      view_count        = v$view_count %||% NA_integer_,
      like_count        = v$like_count %||% NA_integer_,
      comment_count     = v$comment_count %||% NA_integer_,
      share_count       = v$share_count %||% NA_integer_,
      hashtags          = paste(v$hashtag_names %||% character(0), collapse = ", "),
      voice_to_text     = v$voice_to_text %||% NA_character_
    )
  }))

  # Deduplicate and sort by engagement
  df <- deduplicate(df, "id")
  df <- df |>
    dplyr::mutate(engagement = like_count + comment_count + share_count) |>
    dplyr::arrange(dplyr::desc(engagement)) |>
    dplyr::slice_head(n = max_videos)

  # Save raw and processed
  save_json(all_videos, data_path("raw", "tiktok", "videos_raw.json"))
  save_csv(df, data_path("processed", "tiktok_videos.csv"))

  log_msg(glue::glue("Collected {nrow(df)} TikTok videos"))
  df
}

#' Collect comments for a single TikTok video
#'
#' @param video_id TikTok video ID
#' @param max_comments Maximum comments to collect (default 20)
#' @return A tibble of comments
collect_tiktok_comments <- function(video_id, max_comments = MAX_COMMENTS_PER_VIDEO) {
  log_msg(glue::glue("Collecting comments for TikTok video {video_id}"))

  body <- list(
    video_id = video_id,
    max_count = min(max_comments, 100L),
    fields = c("id", "text", "like_count", "create_time", "parent_comment_id")
  )

  all_comments <- list()
  has_more <- TRUE
  cursor <- 0L

  while (has_more && length(all_comments) < max_comments) {
    body$cursor <- cursor

    resp <- tryCatch({
      tiktok_request("/research/video/comment/list/") |>
        httr2::req_body_json(body) |>
        httr2::req_perform()
    }, error = function(e) {
      log_msg(glue::glue("Comment API error: {e$message}"), "ERROR")
      return(NULL)
    })

    if (is.null(resp)) break

    data <- httr2::resp_body_json(resp)

    if (length(data$data$comments) > 0) {
      all_comments <- c(all_comments, data$data$comments)
    }

    has_more <- isTRUE(data$data$has_more)
    cursor <- data$data$cursor %||% (cursor + 100L)
  }

  if (length(all_comments) == 0) {
    return(dplyr::tibble())
  }

  df <- dplyr::bind_rows(lapply(all_comments, function(c) {
    dplyr::tibble(
      comment_id   = c$id %||% NA_character_,
      video_id     = video_id,
      platform     = "tiktok",
      text         = c$text %||% NA_character_,
      like_count   = c$like_count %||% NA_integer_,
      create_time  = as.POSIXct(c$create_time %||% NA, origin = "1970-01-01"),
      is_reply     = !is.null(c$parent_comment_id)
    )
  }))

  # Sort by likes, keep top N
  df |>
    dplyr::arrange(dplyr::desc(like_count)) |>
    dplyr::slice_head(n = max_comments)
}
