#' @title Instagram Data Collector
#' @description Collect posts and comments from Instagram Graph API.

#' Search Instagram for posts matching RRM hashtags
#'
#' Uses the Instagram Graph API hashtag search endpoints:
#' 1. ig_hashtag_search to get hashtag IDs
#' 2. {hashtag-id}/top_media to get top posts
#' Post-filters by date since the API doesn't support date filtering.
#'
#' @param hashtags Character vector of hashtags (default from search_terms.R)
#' @param start_date Start date for filtering (default from search_terms.R)
#' @param end_date End date for filtering (default from search_terms.R)
#' @param max_posts Maximum posts to return (default 100)
#' @return A tibble of post metadata
collect_instagram_posts <- function(
    hashtags = HASHTAGS,
    start_date = DATE_START,
    end_date = DATE_END,
    max_posts = MAX_VIDEOS_PER_PLATFORM
) {
  ensure_data_dirs()
  log_msg("Starting Instagram post collection")

  account_id <- instagram_account_id()
  all_posts <- list()

  for (hashtag in hashtags) {
    log_msg(glue::glue("Searching Instagram hashtag: #{hashtag}"))

    # Step 1: Get hashtag ID
    hashtag_id <- tryCatch({
      resp <- instagram_request("/ig_hashtag_search") |>
        httr2::req_url_query(
          user_id = account_id,
          q = hashtag
        ) |>
        httr2::req_perform()

      data <- httr2::resp_body_json(resp)
      if (length(data$data) > 0) data$data[[1]]$id else NULL
    }, error = function(e) {
      log_msg(glue::glue("Hashtag search failed for #{hashtag}: {e$message}"), "ERROR")
      return(NULL)
    })

    if (is.null(hashtag_id)) next

    # Step 2: Get top media for this hashtag
    media_resp <- tryCatch({
      instagram_request(glue::glue("/{hashtag_id}/top_media")) |>
        httr2::req_url_query(
          user_id = account_id,
          fields = "id,caption,timestamp,like_count,comments_count,media_type,permalink,media_url"
        ) |>
        httr2::req_perform()
    }, error = function(e) {
      log_msg(glue::glue("Top media fetch failed for #{hashtag}: {e$message}"), "ERROR")
      return(NULL)
    })

    if (is.null(media_resp)) next

    media_data <- httr2::resp_body_json(media_resp)
    if (length(media_data$data) > 0) {
      # Tag each post with the search hashtag
      for (post in media_data$data) {
        post$search_hashtag <- hashtag
        all_posts <- c(all_posts, list(post))
      }
    }
  }

  if (length(all_posts) == 0) {
    log_msg("No Instagram posts found", "WARN")
    return(dplyr::tibble())
  }

  # Convert to data frame
  df <- dplyr::bind_rows(lapply(all_posts, function(p) {
    dplyr::tibble(
      id              = p$id %||% NA_character_,
      platform        = "instagram",
      username        = NA_character_,
      description     = p$caption %||% NA_character_,
      create_time     = lubridate::ymd_hms(p$timestamp %||% NA),
      view_count      = NA_integer_,
      like_count      = p$like_count %||% NA_integer_,
      comment_count   = p$comments_count %||% NA_integer_,
      share_count     = NA_integer_,
      hashtags        = p$search_hashtag %||% NA_character_,
      media_type      = p$media_type %||% NA_character_,
      permalink       = p$permalink %||% NA_character_
    )
  }))

  # Post-filter by date range
  df <- df |>
    dplyr::filter(
      is.na(create_time) |
      (create_time >= as.POSIXct(start_date) & create_time <= as.POSIXct(end_date + 1))
    )

  # Deduplicate and sort by engagement
  df <- deduplicate(df, "id")
  df <- df |>
    dplyr::mutate(engagement = dplyr::coalesce(like_count, 0L) +
                    dplyr::coalesce(comment_count, 0L)) |>
    dplyr::arrange(dplyr::desc(engagement)) |>
    dplyr::slice_head(n = max_posts)

  # Save
  save_json(all_posts, data_path("raw", "instagram", "posts_raw.json"))
  save_csv(df, data_path("processed", "instagram_posts.csv"))

  log_msg(glue::glue("Collected {nrow(df)} Instagram posts"))
  df
}

#' Collect comments for a single Instagram post
#'
#' @param media_id Instagram media ID
#' @param max_comments Maximum comments to collect (default 20)
#' @return A tibble of comments
collect_instagram_comments <- function(media_id, max_comments = MAX_COMMENTS_PER_VIDEO) {
  log_msg(glue::glue("Collecting comments for Instagram post {media_id}"))

  resp <- tryCatch({
    instagram_request(glue::glue("/{media_id}/comments")) |>
      httr2::req_url_query(
        fields = "id,text,timestamp,like_count,username"
      ) |>
      httr2::req_perform()
  }, error = function(e) {
    log_msg(glue::glue("Instagram comment error: {e$message}"), "ERROR")
    return(NULL)
  })

  if (is.null(resp)) return(dplyr::tibble())

  data <- httr2::resp_body_json(resp)
  if (length(data$data) == 0) return(dplyr::tibble())

  df <- dplyr::bind_rows(lapply(data$data, function(c) {
    dplyr::tibble(
      comment_id   = c$id %||% NA_character_,
      video_id     = media_id,
      platform     = "instagram",
      text         = c$text %||% NA_character_,
      like_count   = c$like_count %||% NA_integer_,
      create_time  = lubridate::ymd_hms(c$timestamp %||% NA),
      is_reply     = FALSE
    )
  }))

  df |>
    dplyr::arrange(dplyr::desc(like_count)) |>
    dplyr::slice_head(n = max_comments)
}
