#' @title Search Terms Configuration
#' @description Hashtags, keywords, and date ranges for data collection.

# Hashtags to search (without #)
HASHTAGS <- c(

"NaProTechnology",
  "CreightonModel",
  "RRM",
  "restorativereproductivemedicine",
  "NaProTECHNOLOGY",
  "FertilityCare",
  "NaturalFamilyPlanning",
  "NFP",
  "CatholicFertility",
  "RestorativeReproductiveMedicine"
)

# Keywords for text-based search
KEYWORDS <- c(
  "restorative reproductive medicine",
  "NaPro technology",
  "NaProTECHNOLOGY",
  "Creighton Model",
  "fertility care center",
  "natural procreative technology",
  "RRM fertility",
  "NaPro doctor"
)

# Date range for collection
DATE_START <- as.Date("2024-01-01")
DATE_END   <- Sys.Date()

# TikTok Research API max date window is 30 days
TIKTOK_MAX_DATE_WINDOW_DAYS <- 30L

#' Split a date range into chunks of max_days
#'
#' @param start Start date
#' @param end End date
#' @param max_days Maximum days per chunk (default 30)
#' @return A list of two-element vectors c(start, end) for each chunk
chunk_date_range <- function(start = DATE_START, end = DATE_END,
                             max_days = TIKTOK_MAX_DATE_WINDOW_DAYS) {
  chunks <- list()
  current <- start
  while (current < end) {
    chunk_end <- min(current + max_days, end)
    chunks <- c(chunks, list(c(current, chunk_end)))
    current <- chunk_end
  }
  chunks
}
