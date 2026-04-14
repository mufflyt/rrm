#!/usr/bin/env Rscript
#' Master Pipeline: Runs the complete data collection and analysis workflow.
#'
#' Prerequisites:
#'   1. Copy .env.example to .env and add your API credentials
#'   2. Install packages: install.packages() per DESCRIPTION
#'
#' Usage: Rscript scripts/00_run_full_pipeline.R
#'
#' After this completes:
#'   - Launch Shiny app for manual coding: shiny::runApp("app")
#'   - Both coders complete coding
#'   - Run: Rscript scripts/07_generate_abstract.R

cat("=" |> strrep(60), "\n")
cat("RRM Social Media Research - Full Pipeline\n")
cat("=" |> strrep(60), "\n\n")

# Source all project code
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

ensure_data_dirs()

# ------------------------------------------------------------------
# PHASE 1: Data Collection
# ------------------------------------------------------------------
cat("\n>>> PHASE 1: DATA COLLECTION <<<\n\n")

# --- TikTok ---
cat("--- Collecting TikTok videos ---\n")
tiktok_videos <- tryCatch({
  collect_tiktok_videos()
}, error = function(e) {
  cat("TikTok collection failed:", e$message, "\n")
  cat("Check your TIKTOK_CLIENT_KEY and TIKTOK_CLIENT_SECRET in .env\n")
  dplyr::tibble()
})

if (nrow(tiktok_videos) > 0) {
  cat(sprintf("  TikTok: %d videos collected\n", nrow(tiktok_videos)))
} else {
  cat("  TikTok: No videos collected. Checking for existing data...\n")
  path <- data_path("processed", "tiktok_videos.csv")
  if (file.exists(path)) {
    tiktok_videos <- readr::read_csv(path, show_col_types = FALSE)
    cat(sprintf("  Loaded %d existing TikTok videos\n", nrow(tiktok_videos)))
  }
}

# --- Instagram ---
cat("\n--- Collecting Instagram posts ---\n")
instagram_posts <- tryCatch({
  collect_instagram_posts()
}, error = function(e) {
  cat("Instagram collection failed:", e$message, "\n")
  cat("Check your INSTAGRAM_ACCESS_TOKEN and INSTAGRAM_BUSINESS_ACCOUNT_ID in .env\n")
  dplyr::tibble()
})

if (nrow(instagram_posts) > 0) {
  cat(sprintf("  Instagram: %d posts collected\n", nrow(instagram_posts)))
} else {
  cat("  Instagram: No posts collected. Checking for existing data...\n")
  path <- data_path("processed", "instagram_posts.csv")
  if (file.exists(path)) {
    instagram_posts <- readr::read_csv(path, show_col_types = FALSE)
    cat(sprintf("  Loaded %d existing Instagram posts\n", nrow(instagram_posts)))
  }
}

# Combine
all_videos <- dplyr::bind_rows(
  dplyr::select(tiktok_videos, dplyr::any_of(c(
    "id", "platform", "username", "description", "create_time",
    "view_count", "like_count", "comment_count", "share_count",
    "hashtags", "engagement"
  ))),
  dplyr::select(instagram_posts, dplyr::any_of(c(
    "id", "platform", "username", "description", "create_time",
    "view_count", "like_count", "comment_count", "share_count",
    "hashtags", "engagement"
  )))
)

if (nrow(all_videos) == 0) {
  cat("\nNo videos from either platform. Exiting.\n")
  quit(status = 1)
}

cat(sprintf("\nTotal videos: %d (TikTok: %d, Instagram: %d)\n",
            nrow(all_videos), nrow(tiktok_videos), nrow(instagram_posts)))

# --- Comments ---
cat("\n--- Collecting comments ---\n")
comments <- collect_all_comments(all_videos)
cat(sprintf("  Collected %d comments\n", nrow(comments)))

# ------------------------------------------------------------------
# PHASE 2: Sentiment Analysis
# ------------------------------------------------------------------
cat("\n>>> PHASE 2: SENTIMENT ANALYSIS <<<\n\n")

if (nrow(comments) > 0) {
  comments_scored <- run_sentiment_analysis(comments)
  video_sentiment <- aggregate_sentiment_by_video(comments_scored)
  save_csv(video_sentiment, data_path("processed", "video_sentiment.csv"))

  cat(sprintf("  Sentiment labels (syuzhet): positive=%d, negative=%d, neutral=%d\n",
    sum(comments_scored$vader_label == "positive", na.rm = TRUE),
    sum(comments_scored$vader_label == "negative", na.rm = TRUE),
    sum(comments_scored$vader_label == "neutral", na.rm = TRUE)
  ))
} else {
  cat("  No comments to analyze.\n")
  comments_scored <- dplyr::tibble()
  video_sentiment <- dplyr::tibble()
}

# ------------------------------------------------------------------
# PHASE 3: Preliminary Statistics (pre-coding)
# ------------------------------------------------------------------
cat("\n>>> PHASE 3: PRELIMINARY STATISTICS <<<\n\n")

# Merge sentiment into videos
if (nrow(video_sentiment) > 0) {
  all_videos <- dplyr::left_join(
    all_videos, video_sentiment,
    by = c("id" = "video_id", "platform")
  )
}

# Descriptive stats
engagement_vars <- intersect(
  c("view_count", "like_count", "comment_count", "share_count"),
  names(all_videos)
)
desc <- descriptive_stats(all_videos, engagement_vars)
cat("Engagement descriptive statistics:\n")
print(desc)

# Platform comparison
if (length(unique(all_videos$platform)) == 2 && "like_count" %in% names(all_videos)) {
  cat("\nPlatform comparison (like_count):\n")
  comp <- compare_two_groups(all_videos, "like_count", "platform")
  print(comp)
}

# ------------------------------------------------------------------
# PHASE 4: Generate visualizations
# ------------------------------------------------------------------
cat("\n>>> PHASE 4: VISUALIZATIONS <<<\n\n")

p1 <- plot_engagement_boxplot(all_videos, "like_count")
save_plot(p1, "engagement_boxplot.png")

p2 <- plot_timeline(all_videos)
save_plot(p2, "timeline.png")

if ("vader_compound" %in% names(comments_scored) && nrow(comments_scored) > 0) {
  p3 <- plot_sentiment_violin(comments_scored)
  save_plot(p3, "sentiment_violin.png")
}

# ------------------------------------------------------------------
# Summary
# ------------------------------------------------------------------
cat("\n", "=" |> strrep(60), "\n")
cat("COLLECTION & ANALYSIS COMPLETE\n")
cat("=" |> strrep(60), "\n\n")

cat("Output files in data/:\n")
for (f in list.files("data", recursive = TRUE)) {
  cat(sprintf("  %s\n", f))
}

cat("\n>>> NEXT STEPS <<<\n")
cat("1. Launch coding app:  shiny::runApp('app')\n")
cat("2. CODER 1 completes all videos\n")
cat("3. CODER 2 completes all videos (separate session)\n")
cat("4. Run:  Rscript scripts/06_run_coding_analysis.R\n")
cat("5. Run:  Rscript scripts/07_generate_abstract.R\n")
