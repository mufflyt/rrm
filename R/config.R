#' @title Project Configuration
#' @description Loads settings from .env and provides project-wide constants.

#' Get a configuration value from environment
#'
#' @param key Environment variable name
#' @param default Default value if not set
#' @return Character value
get_config <- function(key, default = "") {
  val <- Sys.getenv(key, unset = default)
  if (val == "" && default == "") {
    cli::cli_warn("Config key {.val {key}} is not set. Check your .env file.")
  }
  val
}

#' Get the data directory path
#'
#' @return Path to data directory
data_dir <- function() {
  dir <- Sys.getenv("DATA_DIR", unset = "data")
  dir
}

#' Get a subdirectory path under data/, creating it if needed
#'
#' @param ... Path components relative to data/
#' @return Full path (character)
data_path <- function(...) {
  path <- file.path(data_dir(), ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  path
}

#' Ensure all data directories exist
ensure_data_dirs <- function() {
  dirs <- c(
    file.path(data_dir(), "raw", "tiktok"),
    file.path(data_dir(), "raw", "instagram"),
    file.path(data_dir(), "processed"),
    file.path(data_dir(), "coded"),
    file.path(data_dir(), "exports")
  )
  for (d in dirs) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(dirs)
}

#' Log level from config
log_level <- function() {
  toupper(Sys.getenv("LOG_LEVEL", unset = "INFO"))
}

# Collection defaults
MAX_VIDEOS_PER_PLATFORM <- 100L
MAX_COMMENTS_PER_VIDEO <- 20L
