#!/usr/bin/env Rscript
#' Collect TikTok videos and comments matching RRM search terms.
#'
#' Usage: Rscript scripts/01_collect_tiktok.R

# Source all project code
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
setup_logging <- function() {
  # Simple setup since logging_config is already in utils
}

cat("=== RRM TikTok Collection ===\n\n")

# Collect videos
videos <- collect_tiktok_videos()

if (nrow(videos) == 0) {
  cat("No videos collected. Check API credentials and search terms.\n")
  quit(status = 1)
}

cat(sprintf("Collected %d videos\n", nrow(videos)))

# Collect comments for each video
comments <- collect_all_comments(videos)

cat(sprintf("Collected %d comments across %d videos\n",
            nrow(comments), nrow(videos)))
cat("\nDone! Results saved to data/processed/\n")
