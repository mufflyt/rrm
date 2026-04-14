#' @title Data Export
#' @description CSV and multi-sheet Excel export of results.

#' Export a data frame to CSV
#'
#' @param df Data frame to export
#' @param filename Output filename
#' @return File path (invisibly)
export_csv <- function(df, filename) {
  path <- data_path("exports", filename)
  readr::write_csv(df, path)
  log_msg(glue::glue("Exported CSV: {path} ({nrow(df)} rows)"))
  invisible(path)
}

#' Export all results to a multi-sheet Excel workbook
#'
#' @param results A named list of data frames/tibbles
#' @param filename Output filename (default "rrm_results.xlsx")
#' @return File path (invisibly)
export_excel <- function(results, filename = "rrm_results.xlsx") {
  path <- data_path("exports", filename)

  wb <- openxlsx::createWorkbook()

  for (sheet_name in names(results)) {
    df <- results[[sheet_name]]
    if (!is.data.frame(df)) next

    # Truncate sheet name to Excel's 31-char limit
    safe_name <- substr(sheet_name, 1, 31)
    openxlsx::addWorksheet(wb, safe_name)
    openxlsx::writeDataTable(wb, safe_name, df)

    # Auto-width columns
    openxlsx::setColWidths(wb, safe_name,
                           cols = seq_len(ncol(df)), widths = "auto")
  }

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  log_msg(glue::glue(
    "Exported Excel: {path} ({length(results)} sheets)"
  ))
  invisible(path)
}

#' Create the final export with all results
#'
#' @param videos_df Videos data
#' @param comments_df Comments with sentiment
#' @param coding_df Coding data
#' @param stats_results List of statistical results
#' @param icr_results Inter-coder reliability results
#' @return File path to the Excel workbook
export_all_results <- function(videos_df = NULL, comments_df = NULL,
                               coding_df = NULL, stats_results = NULL,
                               icr_results = NULL) {
  sheets <- list()

  if (!is.null(videos_df) && nrow(videos_df) > 0) {
    sheets[["Videos"]] <- videos_df
  }
  if (!is.null(comments_df) && nrow(comments_df) > 0) {
    sheets[["Comments"]] <- comments_df
  }
  if (!is.null(coding_df) && nrow(coding_df) > 0) {
    sheets[["Coding"]] <- coding_df
  }
  if (!is.null(icr_results) && nrow(icr_results) > 0) {
    sheets[["Intercoder Reliability"]] <- icr_results
  }
  if (!is.null(stats_results)) {
    for (name in names(stats_results)) {
      if (is.data.frame(stats_results[[name]])) {
        sheets[[name]] <- stats_results[[name]]
      }
    }
  }

  if (length(sheets) == 0) {
    log_msg("No data to export", "WARN")
    return(invisible(NULL))
  }

  export_excel(sheets)
}
