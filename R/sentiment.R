#' @title Sentiment Analysis
#' @description Syuzhet/VADER (primary) + sentimentr (secondary) dual sentiment pipeline.
#'
#' Uses syuzhet::get_sentiment() with method="syuzhet" as primary scorer
#' (VADER R package unavailable for this R version), and sentimentr as secondary.

#' Run syuzhet sentiment analysis on comments
#'
#' @param comments_df A tibble with a text_clean column
#' @return The input tibble with vader_compound and vader_label columns added
run_vader_sentiment <- function(comments_df) {
  if (nrow(comments_df) == 0) return(comments_df)
  log_msg("Running syuzhet sentiment analysis (primary)")

  scores <- syuzhet::get_sentiment(comments_df$text_clean, method = "syuzhet")

  comments_df |>
    dplyr::mutate(
      vader_compound = scores,
      vader_label    = dplyr::case_when(
        vader_compound >  0.1 ~ "positive",
        vader_compound < -0.1 ~ "negative",
        TRUE                  ~ "neutral"
      )
    )
}

#' Run sentimentr analysis on comments
#'
#' @param comments_df A tibble with a text_clean column
#' @return The input tibble with sentimentr_score added
run_sentimentr <- function(comments_df) {
  if (nrow(comments_df) == 0) return(comments_df)
  log_msg("Running sentimentr analysis (secondary)")

  scores <- sentimentr::sentiment_by(comments_df$text_clean)

  comments_df |>
    dplyr::mutate(
      sentimentr_score = scores$ave_sentiment,
      sentimentr_label = dplyr::case_when(
        sentimentr_score >  0.1 ~ "positive",
        sentimentr_score < -0.1 ~ "negative",
        TRUE                    ~ "neutral"
      )
    )
}

#' Run full dual sentiment pipeline
#'
#' Applies both syuzhet and sentimentr, then computes agreement between them.
#'
#' @param comments_df A tibble with text_clean column
#' @return Tibble with sentiment scores from both methods
run_sentiment_analysis <- function(comments_df) {
  if (nrow(comments_df) == 0) return(comments_df)

  df <- comments_df |>
    run_vader_sentiment() |>
    run_sentimentr()

  # Agreement flag
  df <- df |>
    dplyr::mutate(
      sentiment_agree = (vader_label == sentimentr_label)
    )

  agreement_pct <- mean(df$sentiment_agree, na.rm = TRUE) * 100
  log_msg(glue::glue(
    "Sentiment analysis complete. Agreement: {round(agreement_pct, 1)}%"
  ))

  save_csv(df, data_path("processed", "comments_with_sentiment.csv"))
  df
}

#' Aggregate sentiment scores per video
#'
#' @param comments_df Tibble with sentiment scores and video_id
#' @return Tibble with one row per video and mean sentiment
aggregate_sentiment_by_video <- function(comments_df) {
  comments_df |>
    dplyr::group_by(video_id, platform) |>
    dplyr::summarise(
      n_comments         = dplyr::n(),
      mean_vader         = mean(vader_compound, na.rm = TRUE),
      sd_vader           = sd(vader_compound, na.rm = TRUE),
      mean_sentimentr    = mean(sentimentr_score, na.rm = TRUE),
      sd_sentimentr      = sd(sentimentr_score, na.rm = TRUE),
      pct_positive_vader = mean(vader_label == "positive", na.rm = TRUE),
      pct_negative_vader = mean(vader_label == "negative", na.rm = TRUE),
      pct_neutral_vader  = mean(vader_label == "neutral", na.rm = TRUE),
      .groups = "drop"
    )
}
