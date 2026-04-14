#' @title Statistical Analysis
#' @description Descriptive stats, t-tests, ANOVA, logistic regression, chi-square.

#' Compute descriptive statistics for numeric columns
#'
#' @param df A data frame
#' @param vars Character vector of numeric column names
#' @return A tibble with descriptive stats per variable
descriptive_stats <- function(df, vars) {
  purrr::map_dfr(vars, function(v) {
    x <- df[[v]]
    x <- x[!is.na(x)]
    dplyr::tibble(
      variable = v,
      n        = length(x),
      mean     = mean(x),
      sd       = sd(x),
      median   = median(x),
      q1       = quantile(x, 0.25),
      q3       = quantile(x, 0.75),
      iqr      = IQR(x),
      min      = min(x),
      max      = max(x)
    )
  })
}

#' Compare a numeric variable between two groups (platform comparison)
#'
#' Runs both parametric (Welch t-test) and non-parametric (Mann-Whitney U).
#'
#' @param df Data frame
#' @param value_col Numeric column to compare
#' @param group_col Grouping column (must have exactly 2 levels)
#' @return A tibble with test results
compare_two_groups <- function(df, value_col, group_col = "platform") {
  groups <- unique(df[[group_col]])
  stopifnot(length(groups) == 2)

  g1 <- df[[value_col]][df[[group_col]] == groups[1]]
  g2 <- df[[value_col]][df[[group_col]] == groups[2]]

  # Remove NAs
  g1 <- g1[!is.na(g1)]
  g2 <- g2[!is.na(g2)]

  t_result <- t.test(g1, g2)
  w_result <- wilcox.test(g1, g2, exact = FALSE)

  dplyr::tibble(
    variable       = value_col,
    group_1        = groups[1],
    group_2        = groups[2],
    n_1            = length(g1),
    n_2            = length(g2),
    mean_1         = mean(g1),
    mean_2         = mean(g2),
    t_statistic    = t_result$statistic,
    t_p_value      = t_result$p.value,
    t_ci_lower     = t_result$conf.int[1],
    t_ci_upper     = t_result$conf.int[2],
    mann_whitney_W = w_result$statistic,
    mann_whitney_p = w_result$p.value
  )
}

#' Compare a numeric variable across multiple groups
#'
#' Runs both ANOVA and Kruskal-Wallis.
#'
#' @param df Data frame
#' @param value_col Numeric column
#' @param group_col Grouping column
#' @return A tibble with test results
compare_multi_groups <- function(df, value_col, group_col) {
  formula <- stats::as.formula(paste(value_col, "~", group_col))

  aov_result <- stats::aov(formula, data = df)
  aov_summary <- summary(aov_result)
  f_stat <- aov_summary[[1]]$`F value`[1]
  f_p <- aov_summary[[1]]$`Pr(>F)`[1]

  kw_result <- stats::kruskal.test(formula, data = df)

  dplyr::tibble(
    variable          = value_col,
    group_col         = group_col,
    n_groups          = length(unique(df[[group_col]])),
    anova_F           = f_stat,
    anova_p           = f_p,
    kruskal_wallis_H  = kw_result$statistic,
    kruskal_wallis_p  = kw_result$p.value
  )
}

#' Logistic regression: predict positive RRM attitude
#'
#' @param df Data frame with attitude and predictor columns
#' @param predictors Character vector of predictor column names
#' @return A list with model object and tidy summary
logistic_regression_attitude <- function(df, predictors) {
  # Binary outcome: positive vs non-positive
  df <- df |>
    dplyr::mutate(positive_attitude = as.integer(attitude == "positive"))

  formula_str <- paste("positive_attitude ~", paste(predictors, collapse = " + "))
  formula <- stats::as.formula(formula_str)

  model <- stats::glm(formula, data = df, family = stats::binomial())

  summary_tbl <- broom::tidy(model, conf.int = TRUE, exponentiate = TRUE)

  log_msg(glue::glue("Logistic regression fit with {length(predictors)} predictors"))

  list(
    model   = model,
    summary = summary_tbl
  )
}

#' Chi-square test for association between two categorical variables
#'
#' @param df Data frame
#' @param var1 First categorical column name
#' @param var2 Second categorical column name
#' @return A tibble with test results and contingency table
chi_square_test <- function(df, var1, var2) {
  tbl <- table(df[[var1]], df[[var2]])
  test <- stats::chisq.test(tbl, simulate.p.value = TRUE)

  dplyr::tibble(
    var1          = var1,
    var2          = var2,
    chi_sq        = test$statistic,
    df            = test$parameter,
    p_value       = test$p.value,
    n_obs         = sum(tbl)
  )
}

#' Run the full statistical analysis suite
#'
#' @param videos_df Videos with coding and sentiment data
#' @param comments_df Comments with sentiment scores
#' @return A list of all statistical results
run_full_statistics <- function(videos_df, comments_df) {
  results <- list()

  # 1. Descriptive stats for engagement metrics
  engagement_vars <- c("view_count", "like_count", "comment_count", "share_count")
  available_vars <- intersect(engagement_vars, names(videos_df))
  if (length(available_vars) > 0) {
    results$descriptive_engagement <- descriptive_stats(videos_df, available_vars)
  }

  # 2. Platform comparison for sentiment
  if ("mean_vader" %in% names(videos_df) && "platform" %in% names(videos_df)) {
    results$platform_sentiment <- compare_two_groups(
      videos_df, "mean_vader", "platform"
    )
  }

  # 3. Platform comparison for engagement
  for (v in available_vars) {
    if ("platform" %in% names(videos_df)) {
      results[[paste0("platform_", v)]] <- compare_two_groups(
        videos_df, v, "platform"
      )
    }
  }

  # 4. Chi-square: attitude vs platform
  if (all(c("attitude", "platform") %in% names(videos_df))) {
    results$chi_sq_attitude_platform <- chi_square_test(
      videos_df, "attitude", "platform"
    )
  }

  log_msg("Full statistical analysis complete")
  results
}
