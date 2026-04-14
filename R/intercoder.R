#' @title Inter-Coder Reliability
#' @description Cohen's kappa and Krippendorff's alpha for coding agreement.

#' Compute Cohen's kappa for two coders on a single variable
#'
#' @param coding_df Data frame with coder_id column and the coding variable
#' @param variable Column name to assess agreement on
#' @param coder_ids Two-element character vector of coder IDs
#' @return A list with kappa value and interpretation
cohens_kappa <- function(coding_df, variable, coder_ids = NULL) {
  if (is.null(coder_ids)) {
    coder_ids <- unique(coding_df$coder_id)
  }
  stopifnot(length(coder_ids) == 2)

  c1 <- coding_df |>
    dplyr::filter(coder_id == coder_ids[1]) |>
    dplyr::arrange(video_id) |>
    dplyr::pull(!!rlang::sym(variable))

  c2 <- coding_df |>
    dplyr::filter(coder_id == coder_ids[2]) |>
    dplyr::arrange(video_id) |>
    dplyr::pull(!!rlang::sym(variable))

  # Only compare where both have coded (non-NA)
  valid <- !is.na(c1) & !is.na(c2)
  c1 <- as.character(c1[valid])
  c2 <- as.character(c2[valid])

  if (length(c1) == 0) {
    log_msg(glue::glue("No overlapping codes for {variable}"), "WARN")
    return(list(kappa = NA_real_, interpretation = "insufficient data"))
  }

  result <- irr::kappa2(cbind(c1, c2))

  interpretation <- dplyr::case_when(
    result$value < 0.00 ~ "poor",
    result$value < 0.21 ~ "slight",
    result$value < 0.41 ~ "fair",
    result$value < 0.61 ~ "moderate",
    result$value < 0.81 ~ "substantial",
    TRUE                ~ "almost perfect"
  )

  log_msg(glue::glue(
    "Cohen's kappa for {variable}: {round(result$value, 3)} ({interpretation})"
  ))

  list(
    variable       = variable,
    kappa          = result$value,
    z              = result$statistic,
    p_value        = result$p.value,
    n_subjects     = length(c1),
    interpretation = interpretation
  )
}

#' Compute Krippendorff's alpha for two or more coders
#'
#' @param coding_df Data frame with coder_id and coding variable
#' @param variable Column name to assess
#' @param level Measurement level: "nominal", "ordinal", "interval", "ratio"
#' @return A list with alpha value and interpretation
krippendorff_alpha <- function(coding_df, variable, level = "nominal") {
  coders <- unique(coding_df$coder_id)
  videos <- unique(coding_df$video_id)

  # Create consistent numeric mapping across all coders
  all_vals <- unique(as.character(coding_df[[variable]][!is.na(coding_df[[variable]])]))
  all_vals <- sort(all_vals)
  val_map <- stats::setNames(seq_along(all_vals), all_vals)

  # Build a reliability matrix (coders x items)
  mat <- matrix(NA_real_, nrow = length(coders), ncol = length(videos))
  rownames(mat) <- coders
  colnames(mat) <- videos

  for (i in seq_along(coders)) {
    coder_data <- coding_df |>
      dplyr::filter(coder_id == coders[i])
    for (j in seq_along(videos)) {
      row <- coder_data |> dplyr::filter(video_id == videos[j])
      if (nrow(row) == 1) {
        val <- as.character(row[[variable]])
        if (!is.na(val) && val %in% names(val_map)) {
          mat[i, j] <- val_map[[val]]
        }
      }
    }
  }

  result <- krippendorffsalpha::krippendorffs.alpha(mat, level = level,
                                                     method = "customary",
                                                     confint = FALSE)

  alpha_val <- result$alpha

  interpretation <- if (is.nan(alpha_val) || is.na(alpha_val)) {
    "insufficient data"
  } else if (alpha_val < 0.667) {
    "unacceptable"
  } else if (alpha_val < 0.800) {
    "tentative"
  } else {
    "acceptable"
  }

  log_msg(glue::glue(
    "Krippendorff's alpha for {variable}: {round(alpha_val, 3)} ({interpretation})"
  ))

  list(
    variable       = variable,
    alpha          = alpha_val,
    n_coders       = length(coders),
    n_items        = length(videos),
    level          = level,
    interpretation = interpretation
  )
}

#' Run full inter-coder reliability analysis
#'
#' @param coding_df Data frame with all coders' coding data
#' @return A tibble summarizing reliability for all coded variables
run_intercoder_reliability <- function(coding_df) {
  variables <- c("creator_type", "content_type", "attitude", "mdiscern_score")
  levels <- c("nominal", "nominal", "nominal", "ordinal")

  results <- purrr::map2_dfr(variables, levels, function(var, lvl) {
    kappa_res <- cohens_kappa(coding_df, var)
    alpha_res <- krippendorff_alpha(coding_df, var, level = lvl)

    dplyr::tibble(
      variable             = var,
      cohens_kappa         = kappa_res$kappa,
      kappa_interpretation = kappa_res$interpretation,
      kripp_alpha          = alpha_res$alpha,
      alpha_interpretation = alpha_res$interpretation,
      n_items              = alpha_res$n_items
    )
  })

  save_csv(results, data_path("exports", "intercoder_reliability.csv"))
  log_msg("Inter-coder reliability analysis complete")
  results
}
