#!/usr/bin/env Rscript
#' Collect Instagram posts and comments matching RRM hashtags.
#'
#' Usage: Rscript scripts/02_collect_instagram.R

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}

cat("=== RRM Instagram Collection ===\n\n")

# Collect posts
posts <- collect_instagram_posts()

if (nrow(posts) == 0) {
  cat("No posts collected. Check API credentials and search terms.\n")
  quit(status = 1)
}

cat(sprintf("Collected %d posts\n", nrow(posts)))

# Collect comments
comments <- collect_all_comments(posts)

cat(sprintf("Collected %d comments across %d posts\n",
            nrow(comments), nrow(posts)))
cat("\nDone! Results saved to data/processed/\n")
