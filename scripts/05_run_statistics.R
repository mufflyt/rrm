#!/usr/bin/env Rscript
#' Run full statistical analysis and generate visualizations.
#'
#' Usage: Rscript scripts/05_run_statistics.R

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

cat("=== RRM Statistical Analysis ===\n\n")

# Load data
videos_list <- list()

tiktok_path <- data_path("processed", "tiktok_videos.csv")
if (file.exists(tiktok_path)) {
  videos_list <- c(videos_list, list(readr::read_csv(tiktok_path, show_col_types = FALSE)))
}

insta_path <- data_path("processed", "instagram_posts.csv")
if (file.exists(insta_path)) {
  videos_list <- c(videos_list, list(readr::read_csv(insta_path, show_col_types = FALSE)))
}

if (length(videos_list) == 0) {
  cat("No video data found. Run collection scripts first.\n")
  quit(status = 1)
}

videos <- dplyr::bind_rows(videos_list)

# Merge with sentiment data
sentiment_path <- data_path("processed", "video_sentiment.csv")
if (file.exists(sentiment_path)) {
  sentiment <- readr::read_csv(sentiment_path, show_col_types = FALSE)
  videos <- dplyr::left_join(videos, sentiment, by = c("id" = "video_id", "platform"))
}

# Load comments for sentiment distribution
comments_path <- data_path("processed", "comments_with_sentiment.csv")
comments <- if (file.exists(comments_path)) {
  readr::read_csv(comments_path, show_col_types = FALSE)
} else {
  NULL
}

# Load coding data if available
coding_files <- list.files(data_path("coded", ""), pattern = "_coding\\.csv$",
                            full.names = TRUE)
coding <- if (length(coding_files) > 0) {
  dplyr::bind_rows(lapply(coding_files, readr::read_csv, show_col_types = FALSE))
} else {
  NULL
}

# Run statistics
cat("Running statistical analysis...\n")
stats_results <- run_full_statistics(videos, comments)

# Inter-coder reliability
icr_results <- NULL
if (!is.null(coding) && length(unique(coding$coder_id)) >= 2) {
  cat("Running inter-coder reliability...\n")
  icr_results <- run_intercoder_reliability(coding)
}

# Generate plots
cat("Generating visualizations...\n")
ensure_data_dirs()

p1 <- plot_engagement_boxplot(videos, "like_count")
save_plot(p1, "engagement_boxplot.png")

p2 <- plot_timeline(videos)
save_plot(p2, "timeline.png")

if (!is.null(comments) && "vader_compound" %in% names(comments)) {
  p3 <- plot_sentiment_violin(comments)
  save_plot(p3, "sentiment_violin.png")
}

if (!is.null(coding) && nrow(coding) > 0) {
  if ("content_type" %in% names(coding) && "platform" %in% names(coding)) {
    p4 <- plot_content_type_bar(coding)
    save_plot(p4, "content_types.png")
  }
  if ("attitude" %in% names(coding) && "platform" %in% names(coding)) {
    p5 <- plot_attitude_stacked(coding)
    save_plot(p5, "attitude_distribution.png")
  }
}

# Export all results
cat("Exporting results...\n")
export_all_results(
  videos_df = videos,
  comments_df = comments,
  coding_df = coding,
  stats_results = stats_results,
  icr_results = icr_results
)

cat("\nDone! All results exported to data/exports/\n")
