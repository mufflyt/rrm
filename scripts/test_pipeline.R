#!/usr/bin/env Rscript
#' End-to-end pipeline test with mock data (no API credentials needed).
#'
#' Creates small fake TikTok + Instagram datasets and runs the full pipeline:
#' sentiment analysis, manual coding simulation, intercoder reliability,
#' statistics, visualization, and Excel export.

cat("=== RRM Pipeline Test (Mock Data) ===\n\n")

# Source all project code
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
  source(f)
}

# Use a temp directory for test output
test_data_dir <- file.path(tempdir(), "rrm_test")
Sys.setenv(DATA_DIR = test_data_dir)
ensure_data_dirs()
cat("Test data dir:", test_data_dir, "\n\n")

# ---------- Step 1: Create mock video data ----------
cat("--- Step 1: Creating mock video data ---\n")

set.seed(42)

tiktok_videos <- dplyr::tibble(
  id            = paste0("tt_", 1:10),
  platform      = "tiktok",
  username      = paste0("user_tt_", 1:10),
  description   = c(
    "NaProTechnology changed my life! Finally got answers #NaProTechnology #fertility",
    "Creighton Model charting tutorial for beginners #CreightonModel #NFP",
    "Why I chose restorative reproductive medicine over IVF #RRM",
    "My NaPro doctor helped me find the root cause #NaProTechnology",
    "Fertility awareness methods explained #NaturalFamilyPlanning",
    "RRM is pseudoscience and not evidence-based medicine #fertility",
    "Comparing NaPro to conventional fertility treatments #NaProTechnology",
    "Our journey to conception with Creighton Model #testimonial",
    "What is restorative reproductive medicine? Educational overview #RRM",
    "Warning about NaPro claims that aren't supported by research #fertility"
  ),
  create_time   = seq(as.POSIXct("2024-03-01"), as.POSIXct("2024-11-15"), length.out = 10),
  view_count    = sample(500:50000, 10),
  like_count    = sample(50:5000, 10),
  comment_count = sample(5:200, 10),
  share_count   = sample(1:500, 10),
  hashtags      = c("NaProTechnology, fertility", "CreightonModel, NFP",
                    "RRM", "NaProTechnology", "NaturalFamilyPlanning",
                    "fertility", "NaProTechnology", "testimonial",
                    "RRM", "fertility"),
  voice_to_text = NA_character_
)
tiktok_videos <- dplyr::mutate(tiktok_videos,
  engagement = like_count + comment_count + share_count)

instagram_posts <- dplyr::tibble(
  id            = paste0("ig_", 1:8),
  platform      = "instagram",
  username      = paste0("user_ig_", 1:8),
  description   = c(
    "Grateful for NaProTECHNOLOGY and our fertility care team!",
    "Creighton Model helped us understand our cycle better",
    "Is RRM right for you? Here's what to consider",
    "Our miracle baby thanks to restorative reproductive medicine",
    "NaPro vs IVF: an honest comparison from a patient perspective",
    "Don't waste your time with NaPro - didn't work for us after 2 years",
    "Catholic fertility care options explained by a physician",
    "My experience with a NaPro-trained OB/GYN"
  ),
  create_time   = seq(as.POSIXct("2024-02-15"), as.POSIXct("2024-10-20"), length.out = 8),
  view_count    = NA_integer_,
  like_count    = sample(100:8000, 8),
  comment_count = sample(10:300, 8),
  share_count   = NA_integer_,
  hashtags      = c("NaProTECHNOLOGY", "CreightonModel", "RRM",
                    "restorativereproductivemedicine", "NaProTechnology",
                    "fertility", "CatholicFertility", "NaProTechnology"),
  media_type    = "VIDEO",
  permalink     = paste0("https://instagram.com/p/mock_", 1:8)
)
instagram_posts <- dplyr::mutate(instagram_posts,
  engagement = dplyr::coalesce(like_count, 0L) + dplyr::coalesce(comment_count, 0L))

# Save mock videos
save_csv(tiktok_videos, data_path("processed", "tiktok_videos.csv"))
save_csv(instagram_posts, data_path("processed", "instagram_posts.csv"))

all_videos <- dplyr::bind_rows(
  dplyr::select(tiktok_videos, -dplyr::any_of("voice_to_text")),
  dplyr::select(instagram_posts, -dplyr::any_of(c("media_type", "permalink")))
)

cat(sprintf("  Created %d TikTok videos + %d Instagram posts = %d total\n\n",
            nrow(tiktok_videos), nrow(instagram_posts), nrow(all_videos)))

# ---------- Step 2: Create mock comments ----------
cat("--- Step 2: Creating mock comments ---\n")

comment_texts <- c(
  # Positive
  "This is incredible, thank you for sharing your story!",
  "NaPro saved my fertility. Best decision ever.",
  "Love this! More people need to know about RRM.",
  "Amazing results, so happy for you!",
  "This is exactly what I needed to hear today.",
  "Thank you doctor for this wonderful explanation!",
  "God bless NaProTechnology and all the doctors who practice it.",
  "Finally an approach that treats the whole person!",
  "So grateful for Creighton Model. Changed everything for us.",
  "Best fertility content on this platform hands down.",
  # Negative
  "This is misinformation. NaPro has no strong evidence base.",
  "Wasted two years on this before going to a real fertility clinic.",
  "Stop promoting pseudoscience to vulnerable couples.",
  "This didn't work for us at all. Very disappointing.",
  "NaPro delays people from getting treatments that actually work.",
  "Dangerous advice that could harm patients.",
  # Neutral
  "Interesting, I'd like to learn more about the research behind this.",
  "Has anyone compared success rates to conventional approaches?",
  "What training do NaPro doctors need?",
  "How long does the Creighton Model take to learn?",
  "Can you share the studies you're referencing?",
  "I'm on the fence about this. Need more information."
)

all_comments <- dplyr::tibble()
for (vid in all_videos$id) {
  n_comments <- sample(3:6, 1)
  comments <- dplyr::tibble(
    comment_id  = paste0(vid, "_c", seq_len(n_comments)),
    video_id    = vid,
    platform    = ifelse(startsWith(vid, "tt"), "tiktok", "instagram"),
    text        = sample(comment_texts, n_comments, replace = FALSE),
    like_count  = sample(0:100, n_comments, replace = TRUE),
    create_time = as.POSIXct("2024-06-01") + sample(1:10000, n_comments),
    is_reply    = sample(c(TRUE, FALSE), n_comments, replace = TRUE, prob = c(0.2, 0.8))
  )
  all_comments <- dplyr::bind_rows(all_comments, comments)
}

all_comments <- dplyr::mutate(all_comments, text_clean = normalize_text(text))
save_csv(all_comments, data_path("processed", "all_comments.csv"))

cat(sprintf("  Created %d mock comments across %d videos\n\n",
            nrow(all_comments), nrow(all_videos)))

# ---------- Step 3: Run sentiment analysis ----------
cat("--- Step 3: Running sentiment analysis ---\n")

comments_scored <- run_sentiment_analysis(all_comments)

cat(sprintf("  Sentiment scored for %d comments\n", nrow(comments_scored)))
cat(sprintf("  VADER labels: %s\n",
  paste(names(table(comments_scored$vader_label)),
        table(comments_scored$vader_label), sep = "=", collapse = ", ")))
cat(sprintf("  sentimentr labels: %s\n",
  paste(names(table(comments_scored$sentimentr_label)),
        table(comments_scored$sentimentr_label), sep = "=", collapse = ", ")))
cat(sprintf("  Agreement: %.1f%%\n\n",
  mean(comments_scored$sentiment_agree, na.rm = TRUE) * 100))

# Aggregate by video
video_sentiment <- aggregate_sentiment_by_video(comments_scored)
save_csv(video_sentiment, data_path("processed", "video_sentiment.csv"))

# ---------- Step 4: Simulate manual coding (2 coders) ----------
cat("--- Step 4: Simulating manual coding by 2 coders ---\n")

simulate_coding <- function(video_ids, coder_id, agreement_rate = 0.8) {
  n <- length(video_ids)
  dplyr::tibble(
    video_id       = video_ids,
    coder_id       = coder_id,
    creator_type   = sample(CREATOR_TYPES, n, replace = TRUE,
                            prob = c(0.3, 0.35, 0.15, 0.1, 0.1)),
    content_type   = sample(CONTENT_TYPES, n, replace = TRUE,
                            prob = c(0.3, 0.25, 0.15, 0.1, 0.15, 0.05)),
    attitude       = sample(ATTITUDES, n, replace = TRUE,
                            prob = c(0.45, 0.15, 0.25, 0.15)),
    visual_elements = sapply(1:n, function(i) {
      paste(sample(VISUAL_ELEMENTS, sample(1:3, 1)), collapse = ", ")
    }),
    mdiscern_score = sample(1:5, n, replace = TRUE, prob = c(0.05, 0.15, 0.35, 0.30, 0.15)),
    notes          = NA_character_,
    coded_at       = as.character(Sys.time())
  )
}

video_ids <- all_videos$id
coder1 <- simulate_coding(video_ids, "coder_1")

# Coder 2: mostly agrees with coder 1 but with some disagreement
coder2 <- simulate_coding(video_ids, "coder_2")
# Force ~70% agreement on key variables for realistic kappa
agree_idx <- sample(seq_along(video_ids), round(length(video_ids) * 0.7))
coder2$attitude[agree_idx] <- coder1$attitude[agree_idx]
coder2$creator_type[agree_idx] <- coder1$creator_type[agree_idx]
coder2$content_type[agree_idx] <- coder1$content_type[agree_idx]
coder2$mdiscern_score[agree_idx] <- coder1$mdiscern_score[agree_idx]

coding_df <- dplyr::bind_rows(coder1, coder2)
save_csv(coder1, data_path("coded", "coder_1_coding.csv"))
save_csv(coder2, data_path("coded", "coder_2_coding.csv"))

cat(sprintf("  Coder 1: %d videos coded\n", nrow(coder1)))
cat(sprintf("  Coder 2: %d videos coded\n\n", nrow(coder2)))

# ---------- Step 5: Inter-coder reliability ----------
cat("--- Step 5: Inter-coder reliability ---\n")

icr_results <- run_intercoder_reliability(coding_df)
print(icr_results)
cat("\n")

# ---------- Step 6: Merge coding with video data ----------
cat("--- Step 6: Merging data for statistical analysis ---\n")

# Use coder 1's coding as the "consensus" for analysis
videos_coded <- all_videos |>
  dplyr::left_join(
    dplyr::select(coder1, video_id, creator_type, content_type,
                  attitude, mdiscern_score),
    by = c("id" = "video_id")
  ) |>
  dplyr::left_join(video_sentiment, by = c("id" = "video_id", "platform"))

cat(sprintf("  Merged dataset: %d rows x %d columns\n\n", nrow(videos_coded), ncol(videos_coded)))

# ---------- Step 7: Statistical analysis ----------
cat("--- Step 7: Running statistical analysis ---\n")

# Descriptive stats
desc <- descriptive_stats(videos_coded,
  c("like_count", "comment_count", "mean_vader"))
cat("\nDescriptive Statistics:\n")
print(desc)

# Platform comparison
if (length(unique(videos_coded$platform)) == 2) {
  cat("\nPlatform comparison (like_count):\n")
  platform_comp <- compare_two_groups(videos_coded, "like_count", "platform")
  print(platform_comp)
}

# Attitude by platform (chi-square)
cat("\nChi-square: Attitude vs Platform:\n")
chi <- chi_square_test(videos_coded, "attitude", "platform")
print(chi)

# Multi-group comparison: likes by content type
cat("\nANOVA: Likes by Content Type:\n")
anova_result <- compare_multi_groups(videos_coded, "like_count", "content_type")
print(anova_result)

cat("\n")

# ---------- Step 8: Visualizations ----------
cat("--- Step 8: Generating visualizations ---\n")

p1 <- plot_engagement_boxplot(videos_coded, "like_count",
                               "Like Counts by Platform")
save_plot(p1, "engagement_boxplot.png")

p2 <- plot_timeline(videos_coded, "Post Volume Over Time")
save_plot(p2, "timeline.png")

p3 <- plot_sentiment_violin(comments_scored, "Sentiment Distribution")
save_plot(p3, "sentiment_violin.png")

p4 <- plot_attitude_stacked(videos_coded, "Attitude Toward RRM")
save_plot(p4, "attitude_distribution.png")

p5 <- plot_content_type_bar(videos_coded, "Content Type Distribution")
save_plot(p5, "content_types.png")

p6 <- plot_engagement_sentiment(videos_coded, "Engagement vs Sentiment")
save_plot(p6, "engagement_sentiment.png")

cat("\n")

# ---------- Step 9: Excel export ----------
cat("--- Step 9: Exporting results to Excel ---\n")

export_all_results(
  videos_df   = videos_coded,
  comments_df = comments_scored,
  coding_df   = coding_df,
  stats_results = list(
    descriptive = desc,
    platform_likes = platform_comp,
    chi_sq_attitude = chi,
    anova_content = anova_result
  ),
  icr_results = icr_results
)

cat("\n")

# ---------- Summary ----------
cat("=" |> strrep(60), "\n")
cat("PIPELINE TEST COMPLETE\n")
cat("=" |> strrep(60), "\n\n")

cat("Output files:\n")
all_files <- list.files(test_data_dir, recursive = TRUE)
for (f in all_files) {
  full_path <- file.path(test_data_dir, f)
  size <- file.info(full_path)$size
  cat(sprintf("  %s (%s)\n", f, format(size, big.mark = ",")))
}

cat(sprintf("\nTotal files: %d\n", length(all_files)))
cat(sprintf("Test data dir: %s\n", test_data_dir))
cat("\nAll steps completed successfully!\n")
