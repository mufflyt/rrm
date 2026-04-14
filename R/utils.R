#' @title Utility Functions
#' @description Logging, file I/O helpers, and common utilities.

#' Log a message with timestamp
#'
#' @param msg Message to log
#' @param level One of "INFO", "WARN", "ERROR", "DEBUG"
log_msg <- function(msg, level = "INFO") {
  threshold <- log_level()
  levels <- c("DEBUG" = 0, "INFO" = 1, "WARN" = 2, "ERROR" = 3)
  if (levels[[level]] >= levels[[threshold]]) {
    timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    message(glue::glue("[{timestamp}] {level}: {msg}"))
  }
}

#' Save a list/data as JSON
#'
#' @param data Data to save
#' @param path File path
#' @return The path (invisibly)
save_json <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(data, path, pretty = TRUE, auto_unbox = TRUE)
  log_msg(glue::glue("Saved JSON: {path}"))
  invisible(path)
}

#' Read a JSON file
#'
#' @param path File path
#' @return Parsed data
read_json <- function(path) {
  jsonlite::read_json(path, simplifyVector = TRUE)
}

#' Save a data frame to CSV
#'
#' @param df Data frame
#' @param path File path
#' @return The path (invisibly)
save_csv <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(df, path)
  log_msg(glue::glue("Saved {nrow(df)} rows to CSV: {path}"))
  invisible(path)
}

#' Save a data frame to RDS (preserves R types)
#'
#' @param df Data frame
#' @param path File path
#' @return The path (invisibly)
save_rds <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(df, path)
  log_msg(glue::glue("Saved RDS: {path}"))
  invisible(path)
}

#' Deduplicate a data frame by a key column
#'
#' @param df Data frame
#' @param key_col Column name to deduplicate on
#' @return Deduplicated data frame
deduplicate <- function(df, key_col = "id") {
  n_before <- nrow(df)
  df <- dplyr::distinct(df, .data[[key_col]], .keep_all = TRUE)
  n_removed <- n_before - nrow(df)
  if (n_removed > 0) {
    log_msg(glue::glue("Removed {n_removed} duplicate rows by '{key_col}'"))
  }
  df
}

#' Normalize text for analysis (lowercase, remove URLs, trim whitespace)
#'
#' @param text Character vector
#' @return Cleaned character vector
normalize_text <- function(text) {
  text |>
    tolower() |>
    stringr::str_replace_all("https?://\\S+", "") |>
    stringr::str_replace_all("@\\w+", "") |>
    stringr::str_replace_all("#\\w+", "") |>
    stringr::str_squish()
}
