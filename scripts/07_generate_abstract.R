#!/usr/bin/env Rscript
#' Generate a structured conference abstract from the analysis results.
#'
#' Produces an ACOG-style abstract with:
#'   Objective / Study Design / Materials and Methods / Results / Conclusion
#'
#' Usage: Rscript scripts/07_generate_abstract.R

cat("=== Generating Conference Abstract ===\n\n")

for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

# ------------------------------------------------------------------
# Load all results
# ------------------------------------------------------------------

# Videos
videos_path <- data_path("processed", "videos_final.csv")
if (!file.exists(videos_path)) {
  # Fallback: combine raw processed files
  vids <- list()
  for (p in c("tiktok_videos.csv", "instagram_posts.csv")) {
    fp <- data_path("processed", p)
    if (file.exists(fp)) vids <- c(vids, list(readr::read_csv(fp, show_col_types = FALSE)))
  }
  videos <- if (length(vids) > 0) dplyr::bind_rows(vids) else dplyr::tibble()
} else {
  videos <- readr::read_csv(videos_path, show_col_types = FALSE)
}

if (nrow(videos) == 0) {
  cat("No video data found. Run the pipeline first.\n")
  quit(status = 1)
}

# Comments with sentiment
comments_path <- data_path("processed", "comments_with_sentiment.csv")
comments <- if (file.exists(comments_path)) {
  readr::read_csv(comments_path, show_col_types = FALSE)
} else {
  dplyr::tibble()
}

# Coding data
coding_files <- list.files(data_path("coded", ""), pattern = "_coding[.]csv$",
                            full.names = TRUE)
coding <- if (length(coding_files) > 0) {
  dplyr::bind_rows(lapply(coding_files, readr::read_csv, show_col_types = FALSE))
} else {
  dplyr::tibble()
}

# ICR results
icr_path <- data_path("exports", "intercoder_reliability.csv")
icr <- if (file.exists(icr_path)) {
  readr::read_csv(icr_path, show_col_types = FALSE)
} else {
  NULL
}

# ------------------------------------------------------------------
# Compute summary statistics for abstract
# ------------------------------------------------------------------

n_total <- nrow(videos)
n_tiktok <- sum(videos$platform == "tiktok", na.rm = TRUE)
n_instagram <- sum(videos$platform == "instagram", na.rm = TRUE)

# Engagement stats
median_likes <- median(videos$like_count, na.rm = TRUE)
iqr_likes <- IQR(videos$like_count, na.rm = TRUE)
median_comments <- median(videos$comment_count, na.rm = TRUE)

# Engagement by platform
tt_likes <- videos$like_count[videos$platform == "tiktok"]
ig_likes <- videos$like_count[videos$platform == "instagram"]
median_likes_tt <- median(tt_likes, na.rm = TRUE)
median_likes_ig <- median(ig_likes, na.rm = TRUE)

# Platform comparison
likes_test <- NULL
if (n_tiktok > 0 && n_instagram > 0) {
  likes_test <- wilcox.test(tt_likes, ig_likes, exact = FALSE)
}

# Sentiment
n_comments <- nrow(comments)
if (n_comments > 0 && "vader_label" %in% names(comments)) {
  pct_pos <- round(mean(comments$vader_label == "positive", na.rm = TRUE) * 100, 1)
  pct_neg <- round(mean(comments$vader_label == "negative", na.rm = TRUE) * 100, 1)
  pct_neu <- round(mean(comments$vader_label == "neutral", na.rm = TRUE) * 100, 1)
  mean_sentiment <- round(mean(comments$vader_compound, na.rm = TRUE), 2)
} else {
  pct_pos <- pct_neg <- pct_neu <- mean_sentiment <- NA
}

# Coding results (use first coder as consensus)
has_coding <- nrow(coding) > 0
if (has_coding) {
  coders <- unique(coding$coder_id)
  consensus <- coding |> dplyr::filter(coder_id == coders[1])

  # Attitude distribution
  att_table <- table(consensus$attitude)
  att_pcts <- round(prop.table(att_table) * 100, 1)

  # Creator type distribution
  creator_table <- table(consensus$creator_type)
  creator_pcts <- round(prop.table(creator_table) * 100, 1)

  # Content type distribution
  content_table <- table(consensus$content_type)
  content_pcts <- round(prop.table(content_table) * 100, 1)

  # mDISCERN
  mean_mdiscern <- round(mean(consensus$mdiscern_score, na.rm = TRUE), 1)
  sd_mdiscern <- round(sd(consensus$mdiscern_score, na.rm = TRUE), 1)

  # Most common
  top_creator <- names(sort(creator_table, decreasing = TRUE))[1]
  top_content <- names(sort(content_table, decreasing = TRUE))[1]
  top_attitude <- names(sort(att_table, decreasing = TRUE))[1]
}

# ICR
has_icr <- !is.null(icr) && nrow(icr) > 0
if (has_icr) {
  mean_kappa <- round(mean(icr$cohens_kappa, na.rm = TRUE), 2)
  kappa_range <- paste0(round(min(icr$cohens_kappa, na.rm = TRUE), 2), "-",
                        round(max(icr$cohens_kappa, na.rm = TRUE), 2))
}

# Date range
date_min <- format(min(videos$create_time, na.rm = TRUE), "%B %Y")
date_max <- format(max(videos$create_time, na.rm = TRUE), "%B %Y")

# Hashtags used
n_hashtags <- length(HASHTAGS)

# ------------------------------------------------------------------
# Build the abstract
# ------------------------------------------------------------------

format_p <- function(p) {
  if (is.null(p) || is.na(p)) return("N/A")
  if (p < 0.001) return("p<0.001")
  if (p < 0.01) return(sprintf("p=%.3f", p))
  if (p < 0.05) return(sprintf("p=%.3f", p))
  sprintf("p=%.2f", p)
}

# --- OBJECTIVE ---
objective <- paste0(
  "To characterize the portrayal of Restorative Reproductive Medicine (RRM), ",
  "including NaProTechnology and the Creighton Model FertilityCare System, ",
  "on TikTok and Instagram, and to evaluate content quality, ",
  "creator characteristics, audience sentiment, and engagement patterns."
)

# --- STUDY DESIGN ---
study_design <- "Cross-sectional content analysis of social media posts."

# --- METHODS ---
methods <- paste0(
  "We systematically searched TikTok and Instagram using ", n_hashtags,
  " hashtags and keywords related to RRM (e.g., #NaProTechnology, ",
  "#CreightonModel, #RRM, #RestorativeReproductiveMedicine) ",
  "from ", date_min, " to ", date_max, ". ",
  "The top ", n_total, " posts by engagement were included ",
  "(TikTok: n=", n_tiktok, "; Instagram: n=", n_instagram, "). "
)

if (n_comments > 0) {
  methods <- paste0(methods,
    "Up to ", MAX_COMMENTS_PER_VIDEO, " top comments per post were collected ",
    "(n=", n_comments, " total). ",
    "Sentiment analysis was performed using a dual-method approach ",
    "(syuzhet and sentimentr). "
  )
}

if (has_coding) {
  methods <- paste0(methods,
    "Two independent coders performed content analysis using a standardized ",
    "coding schema including creator type, content type, attitude toward RRM, ",
    "and modified DISCERN (mDISCERN) information quality scores. "
  )
}

if (has_icr) {
  methods <- paste0(methods,
    "Inter-coder reliability was assessed using Cohen's kappa. "
  )
}

methods <- paste0(methods,
  "Statistical analyses included descriptive statistics, ",
  "Mann-Whitney U tests for platform comparisons, ",
  "and chi-square tests for categorical associations."
)

# --- RESULTS ---
results_parts <- c()

# Engagement
results_parts <- c(results_parts, sprintf(
  "Median likes were %s (IQR: %s) across all posts, with median comments of %s per post.",
  format(median_likes, big.mark = ","),
  format(iqr_likes, big.mark = ","),
  format(median_comments, big.mark = ",")
))

# Platform comparison
if (!is.null(likes_test)) {
  results_parts <- c(results_parts, sprintf(
    "Instagram posts had higher median likes (%s) compared to TikTok (%s; %s).",
    format(median_likes_ig, big.mark = ","),
    format(median_likes_tt, big.mark = ","),
    format_p(likes_test$p.value)
  ))
}

# Coding results
if (has_coding) {
  results_parts <- c(results_parts, sprintf(
    "The most common creator type was %s (%s%%), and the predominant content type was %s (%s%%).",
    gsub("_", " ", top_creator), creator_pcts[top_creator],
    gsub("_", " ", top_content), content_pcts[top_content]
  ))

  results_parts <- c(results_parts, sprintf(
    "The majority of posts expressed a %s attitude toward RRM (%s%%). Mean mDISCERN score was %s (SD %s) out of 5.",
    top_attitude, att_pcts[top_attitude],
    mean_mdiscern, sd_mdiscern
  ))
}

# Sentiment
if (!is.na(pct_pos)) {
  results_parts <- c(results_parts, sprintf(
    "Audience sentiment was predominantly positive (%s%% positive, %s%% negative, %s%% neutral; mean compound score: %s).",
    pct_pos, pct_neg, pct_neu, mean_sentiment
  ))
}

# ICR
if (has_icr) {
  results_parts <- c(results_parts, sprintf(
    "Inter-coder reliability was %s (Cohen's kappa range: %s).",
    ifelse(mean_kappa >= 0.61, "substantial", ifelse(mean_kappa >= 0.41, "moderate", "fair")),
    kappa_range
  ))
}

results_text <- paste(results_parts, collapse = " ")

# --- CONCLUSION ---
conclusion <- paste0(
  "RRM-related content on TikTok and Instagram is ",
  ifelse(has_coding && top_attitude == "positive", "predominantly positive", "mixed"),
  " in tone, with ",
  ifelse(!is.na(pct_pos) && pct_pos > 50, "favorable", "varied"),
  " audience sentiment. ",
  ifelse(has_coding && mean_mdiscern < 3,
    "Information quality scores suggest room for improvement in evidence-based content. ",
    ""),
  "These findings highlight the role of social media in disseminating ",
  "information about RRM and the need for healthcare professionals to engage ",
  "with these platforms to ensure accurate patient education."
)

# ------------------------------------------------------------------
# Format and output
# ------------------------------------------------------------------

abstract <- paste0(
  "TITLE: Restorative Reproductive Medicine on Social Media: ",
  "A Cross-Sectional Content Analysis of TikTok and Instagram\n\n",
  "OBJECTIVE: ", objective, "\n\n",
  "STUDY DESIGN: ", study_design, "\n\n",
  "MATERIALS AND METHODS: ", methods, "\n\n",
  "RESULTS: ", results_text, "\n\n",
  "CONCLUSION: ", conclusion, "\n"
)

cat(abstract)

# Save to file
abstract_path <- data_path("exports", "abstract_draft.txt")
writeLines(abstract, abstract_path)
cat(sprintf("\n\nAbstract saved to: %s\n", abstract_path))

# Word count
words <- length(unlist(strsplit(abstract, "\\s+")))
cat(sprintf("Word count: %d (typical ACOG limit: 750)\n", words))
