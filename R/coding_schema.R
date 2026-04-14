#' @title Manual Coding Schema
#' @description Factor levels for content coding categories used in the study.

# Creator type
CREATOR_TYPES <- c(
  "healthcare_professional",
  "patient",
  "advocacy_organization",
  "educational_institution",
  "other"
)

# Content type
CONTENT_TYPES <- c(
  "educational",
  "testimonial",
  "promotional",
  "news_commentary",
  "personal_story",
  "other"
)

# Attitude toward RRM
ATTITUDES <- c("positive", "negative", "neutral", "mixed")

# Visual elements (multiple can apply per video)
VISUAL_ELEMENTS <- c(
  "face_to_camera",
  "text_overlay",
  "charts_graphics",
  "medical_imagery",
  "stock_footage",
  "screen_recording",
  "other"
)

# Modified DISCERN quality score (1-5)
MDISCERN_LEVELS <- 1:5
MDISCERN_LABELS <- c("Very Poor", "Poor", "Fair", "Good", "Excellent")

# Platforms
PLATFORMS <- c("tiktok", "instagram")

#' Create an empty coding data frame for a set of videos
#'
#' @param video_ids Character vector of video IDs to code
#' @param coder_id Identifier for the coder (e.g., "coder_1")
#' @return A tibble with one row per video and coding columns pre-filled as NA
create_coding_template <- function(video_ids, coder_id = "coder_1") {
  dplyr::tibble(
    video_id       = video_ids,
    coder_id       = coder_id,
    creator_type   = factor(NA, levels = CREATOR_TYPES),
    content_type   = factor(NA, levels = CONTENT_TYPES),
    attitude       = factor(NA, levels = ATTITUDES),
    visual_elements = NA_character_,
    mdiscern_score = NA_integer_,
    notes          = NA_character_,
    coded_at       = as.POSIXct(NA)
  )
}

#' Validate a coding data frame
#'
#' @param df A coding data frame
#' @return TRUE if valid, otherwise stops with an error
validate_coding <- function(df) {
  stopifnot(
    "video_id" %in% names(df),
    "coder_id" %in% names(df),
    "creator_type" %in% names(df),
    "content_type" %in% names(df),
    "attitude" %in% names(df),
    "mdiscern_score" %in% names(df)
  )
  # Check factor levels where values are not NA
  non_na_ct <- df$creator_type[!is.na(df$creator_type)]
  if (length(non_na_ct) > 0) {
    stopifnot(all(as.character(non_na_ct) %in% CREATOR_TYPES))
  }
  non_na_att <- df$attitude[!is.na(df$attitude)]
  if (length(non_na_att) > 0) {
    stopifnot(all(as.character(non_na_att) %in% ATTITUDES))
  }
  non_na_md <- df$mdiscern_score[!is.na(df$mdiscern_score)]
  if (length(non_na_md) > 0) {
    stopifnot(all(non_na_md %in% MDISCERN_LEVELS))
  }
  invisible(TRUE)
}
