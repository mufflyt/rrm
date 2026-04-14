#!/usr/bin/env Rscript
#' Run sentiment analysis on collected comments.
#'
#' Usage: Rscript scripts/04_run_sentiment.R

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

cat("=== RRM Sentiment Analysis ===\n\n")

comments_path <- data_path("processed", "all_comments.csv")
if (!file.exists(comments_path)) {
  cat("No comments file found. Run collection scripts first.\n")
  quit(status = 1)
}

comments <- readr::read_csv(comments_path, show_col_types = FALSE)

if (!"text_clean" %in% names(comments)) {
  comments <- dplyr::mutate(comments, text_clean = normalize_text(text))
}

cat(sprintf("Running sentiment on %d comments\n", nrow(comments)))

# Run dual sentiment pipeline
comments_scored <- run_sentiment_analysis(comments)

# Aggregate by video
video_sentiment <- aggregate_sentiment_by_video(comments_scored)
save_csv(video_sentiment, data_path("processed", "video_sentiment.csv"))

cat(sprintf("\nSentiment scores generated for %d videos\n", nrow(video_sentiment)))
cat("Results saved to data/processed/\n")
