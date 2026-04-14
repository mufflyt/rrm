#!/usr/bin/env Rscript
#' Post-coding analysis: inter-coder reliability + full statistics.
#'
#' Run this AFTER both coders have completed coding via the Shiny app.
#'
#' Usage: Rscript scripts/06_run_coding_analysis.R

cat("=== Post-Coding Analysis ===\n\n")

for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

# ------------------------------------------------------------------
# Load coding data from both coders
# ------------------------------------------------------------------
coding_files <- list.files(data_path("coded", ""), pattern = "_coding[.]csv$",
                            full.names = TRUE)

if (length(coding_files) == 0) {
  cat("No coding files found in data/coded/\n")
  cat("Run the Shiny app first: shiny::runApp('app')\n")
  quit(status = 1)
}

cat(sprintf("Found %d coder file(s): %s\n",
            length(coding_files), paste(basename(coding_files), collapse = ", ")))

coding_df <- dplyr::bind_rows(
  lapply(coding_files, readr::read_csv, show_col_types = FALSE)
)

coders <- unique(coding_df$coder_id)
cat(sprintf("Coders: %s\n", paste(coders, collapse = ", ")))

# ------------------------------------------------------------------
# Inter-coder reliability (requires 2+ coders)
# ------------------------------------------------------------------
icr_results <- NULL
if (length(coders) >= 2) {
  cat("\n--- Inter-Coder Reliability ---\n")
  icr_results <- run_intercoder_reliability(coding_df)
  cat("\n")
  print(icr_results)
} else {
  cat("\nOnly 1 coder found. Skipping inter-coder reliability.\n")
  cat("Have a second coder complete coding via: shiny::runApp('app')\n")
}

# ------------------------------------------------------------------
# Use consensus coding (coder 1) for analysis
# ------------------------------------------------------------------
consensus <- coding_df |>
  dplyr::filter(coder_id == coders[1]) |>
  dplyr::select(video_id, creator_type, content_type, attitude,
                visual_elements, mdiscern_score)

# Load video data
videos_list <- list()
tiktok_path <- data_path("processed", "tiktok_videos.csv")
insta_path <- data_path("processed", "instagram_posts.csv")
if (file.exists(tiktok_path)) {
  videos_list <- c(videos_list, list(readr::read_csv(tiktok_path, show_col_types = FALSE)))
}
if (file.exists(insta_path)) {
  videos_list <- c(videos_list, list(readr::read_csv(insta_path, show_col_types = FALSE)))
}
videos <- dplyr::bind_rows(videos_list)

# Merge coding + sentiment
sentiment_path <- data_path("processed", "video_sentiment.csv")
if (file.exists(sentiment_path)) {
  sentiment <- readr::read_csv(sentiment_path, show_col_types = FALSE)
  videos <- dplyr::left_join(videos, sentiment, by = c("id" = "video_id", "platform"))
}

videos <- dplyr::left_join(videos, consensus, by = c("id" = "video_id"))

# ------------------------------------------------------------------
# Full statistics
# ------------------------------------------------------------------
cat("\n--- Full Statistical Analysis ---\n\n")

# Descriptive
desc <- descriptive_stats(videos,
  intersect(c("like_count", "comment_count", "share_count", "view_count",
              "mean_vader", "mdiscern_score"), names(videos)))
cat("Descriptive statistics:\n")
print(desc)

# Platform comparisons
stats_results <- list(descriptive = desc)

if (length(unique(videos$platform)) == 2) {
  for (v in c("like_count", "comment_count", "mean_vader")) {
    if (v %in% names(videos)) {
      result <- compare_two_groups(videos, v, "platform")
      stats_results[[paste0("platform_", v)]] <- result
      cat(sprintf("\nPlatform comparison (%s): p = %.4f\n", v, result$t_p_value))
    }
  }
}

# Chi-square tests
if (all(c("attitude", "platform") %in% names(videos))) {
  chi1 <- chi_square_test(videos, "attitude", "platform")
  stats_results$chi_attitude_platform <- chi1
  cat(sprintf("\nChi-square (attitude x platform): p = %.4f\n", chi1$p_value))
}

if (all(c("creator_type", "platform") %in% names(videos))) {
  chi2 <- chi_square_test(videos, "creator_type", "platform")
  stats_results$chi_creator_platform <- chi2
  cat(sprintf("Chi-square (creator_type x platform): p = %.4f\n", chi2$p_value))
}

# ANOVA: engagement by content type
if (all(c("like_count", "content_type") %in% names(videos))) {
  anova_r <- compare_multi_groups(videos, "like_count", "content_type")
  stats_results$anova_likes_content <- anova_r
  cat(sprintf("\nANOVA (likes by content_type): F = %.2f, p = %.4f\n",
              anova_r$anova_F, anova_r$anova_p))
}

# Logistic regression: predict positive attitude
if ("attitude" %in% names(videos)) {
  predictors <- intersect(c("platform", "creator_type", "mdiscern_score"), names(videos))
  if (length(predictors) > 0) {
    lr <- tryCatch({
      logistic_regression_attitude(videos, predictors)
    }, error = function(e) {
      cat(sprintf("Logistic regression skipped: %s\n", e$message))
      NULL
    })
    if (!is.null(lr)) {
      stats_results$logistic_regression <- lr$summary
      cat("\nLogistic regression (positive attitude):\n")
      print(lr$summary)
    }
  }
}

# ------------------------------------------------------------------
# Generate all visualizations
# ------------------------------------------------------------------
cat("\n--- Generating Visualizations ---\n")

save_plot(plot_engagement_boxplot(videos, "like_count"), "engagement_boxplot.png")
save_plot(plot_timeline(videos), "timeline.png")

if ("content_type" %in% names(videos) && "platform" %in% names(videos)) {
  save_plot(plot_content_type_bar(videos), "content_types.png")
}
if ("attitude" %in% names(videos) && "platform" %in% names(videos)) {
  save_plot(plot_attitude_stacked(videos), "attitude_distribution.png")
}
if ("mdiscern_score" %in% names(videos) && "content_type" %in% names(videos)) {
  save_plot(plot_mdiscern_heatmap(videos), "mdiscern_heatmap.png")
}

comments_path <- data_path("processed", "comments_with_sentiment.csv")
if (file.exists(comments_path)) {
  comments <- readr::read_csv(comments_path, show_col_types = FALSE)
  save_plot(plot_sentiment_violin(comments), "sentiment_violin.png")

  if ("mean_vader" %in% names(videos) && "engagement" %in% names(videos)) {
    save_plot(plot_engagement_sentiment(videos), "engagement_sentiment.png")
  }
}

if (!is.null(lr)) {
  save_plot(plot_forest(lr$summary), "forest_plot.png")
}

# ------------------------------------------------------------------
# Export everything
# ------------------------------------------------------------------
cat("\n--- Exporting Results ---\n")

export_all_results(
  videos_df = videos,
  comments_df = if (exists("comments")) comments else NULL,
  coding_df = coding_df,
  stats_results = stats_results,
  icr_results = icr_results
)

# Save merged dataset for abstract generation
save_csv(videos, data_path("processed", "videos_final.csv"))

cat("\n>>> NEXT STEP: Rscript scripts/07_generate_abstract.R <<<\n")
