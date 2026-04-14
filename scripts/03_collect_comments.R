#!/usr/bin/env Rscript
#' Collect comments for already-collected videos from both platforms.
#'
#' Usage: Rscript scripts/03_collect_comments.R

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

cat("=== RRM Comment Collection ===\n\n")

# Load existing video data
tiktok_path <- data_path("processed", "tiktok_videos.csv")
insta_path <- data_path("processed", "instagram_posts.csv")

videos <- dplyr::tibble()
if (file.exists(tiktok_path)) {
  videos <- dplyr::bind_rows(videos, readr::read_csv(tiktok_path, show_col_types = FALSE))
}
if (file.exists(insta_path)) {
  videos <- dplyr::bind_rows(videos, readr::read_csv(insta_path, show_col_types = FALSE))
}

if (nrow(videos) == 0) {
  cat("No video data found. Run collection scripts first.\n")
  quit(status = 1)
}

cat(sprintf("Collecting comments for %d videos\n", nrow(videos)))

comments <- collect_all_comments(videos)

cat(sprintf("Collected %d total comments\n", nrow(comments)))
cat("\nDone! Results saved to data/processed/all_comments.csv\n")
