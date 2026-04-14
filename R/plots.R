#' @title Publication-Quality Visualizations
#' @description ggplot2 charts for the RRM social media analysis.

# Common theme for all plots
theme_rrm <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(color = "grey40"),
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Box plot comparing engagement metrics by platform
#'
#' @param df Videos data frame
#' @param metric Column name of the engagement metric
#' @param title Plot title
#' @return A ggplot object
plot_engagement_boxplot <- function(df, metric = "like_count",
                                   title = "Engagement by Platform") {
  ggplot2::ggplot(df, ggplot2::aes(
    x = platform, y = .data[[metric]], fill = platform
  )) +
    ggplot2::geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::labs(
      title = title,
      x = "Platform", y = stringr::str_to_title(gsub("_", " ", metric))
    ) +
    theme_rrm()
}

#' Bar chart of content type distribution
#'
#' @param coding_df Coding data frame with content_type column
#' @param title Plot title
#' @return A ggplot object
plot_content_type_bar <- function(coding_df,
                                 title = "Content Type Distribution") {
  coding_df |>
    dplyr::count(content_type, platform) |>
    ggplot2::ggplot(ggplot2::aes(
      x = stats::reorder(content_type, n), y = n, fill = platform
    )) +
    ggplot2::geom_col(position = "dodge", alpha = 0.8) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::labs(title = title, x = "Content Type", y = "Count") +
    theme_rrm()
}

#' Violin plot of sentiment distribution by platform
#'
#' @param comments_df Comments with vader_compound column
#' @param title Plot title
#' @return A ggplot object
plot_sentiment_violin <- function(comments_df,
                                 title = "Sentiment Distribution by Platform") {
  ggplot2::ggplot(comments_df, ggplot2::aes(
    x = platform, y = vader_compound, fill = platform
  )) +
    ggplot2::geom_violin(alpha = 0.6, draw_quantiles = c(0.25, 0.5, 0.75)) +
    ggplot2::geom_jitter(width = 0.1, alpha = 0.1, size = 0.5) +
    ggplot2::scale_fill_brewer(palette = "Set2") +
    ggplot2::labs(title = title, x = "Platform", y = "VADER Compound Score") +
    theme_rrm()
}

#' Stacked bar chart of attitude distribution
#'
#' @param coding_df Coding data frame
#' @param title Plot title
#' @return A ggplot object
plot_attitude_stacked <- function(coding_df,
                                 title = "Attitude Toward RRM by Platform") {
  coding_df |>
    dplyr::count(platform, attitude) |>
    dplyr::group_by(platform) |>
    dplyr::mutate(pct = n / sum(n)) |>
    dplyr::ungroup() |>
    ggplot2::ggplot(ggplot2::aes(x = platform, y = pct, fill = attitude)) +
    ggplot2::geom_col(alpha = 0.8) +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    ggplot2::scale_fill_manual(values = c(
      positive = "#2ecc71", negative = "#e74c3c",
      neutral = "#95a5a6", mixed = "#f39c12"
    )) +
    ggplot2::labs(title = title, x = "Platform", y = "Proportion") +
    theme_rrm()
}

#' Heatmap of mDISCERN scores by content type
#'
#' @param coding_df Coding data frame
#' @param title Plot title
#' @return A ggplot object
plot_mdiscern_heatmap <- function(coding_df,
                                 title = "mDISCERN Scores by Content Type") {
  coding_df |>
    dplyr::group_by(content_type, platform) |>
    dplyr::summarise(
      mean_mdiscern = mean(mdiscern_score, na.rm = TRUE),
      .groups = "drop"
    ) |>
    ggplot2::ggplot(ggplot2::aes(
      x = platform, y = content_type, fill = mean_mdiscern
    )) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = round(mean_mdiscern, 1)),
                       color = "white", fontface = "bold") +
    ggplot2::scale_fill_gradient(low = "#e74c3c", high = "#2ecc71") +
    ggplot2::labs(
      title = title, x = "Platform", y = "Content Type",
      fill = "Mean mDISCERN"
    ) +
    theme_rrm()
}

#' Scatter plot of engagement vs sentiment
#'
#' @param df Videos with engagement and sentiment data
#' @param title Plot title
#' @return A ggplot object
plot_engagement_sentiment <- function(df,
                                     title = "Engagement vs Sentiment") {
  ggplot2::ggplot(df, ggplot2::aes(
    x = mean_vader, y = log1p(engagement), color = platform
  )) +
    ggplot2::geom_point(alpha = 0.6, size = 2) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, alpha = 0.2) +
    ggplot2::scale_color_brewer(palette = "Set2") +
    ggplot2::labs(
      title = title,
      x = "Mean VADER Compound", y = "Log(Engagement + 1)"
    ) +
    theme_rrm()
}

#' Time series of post volume by month
#'
#' @param df Videos data frame with create_time column
#' @param title Plot title
#' @return A ggplot object
plot_timeline <- function(df, title = "Post Volume Over Time") {
  df |>
    dplyr::mutate(month = lubridate::floor_date(create_time, "month")) |>
    dplyr::count(month, platform) |>
    ggplot2::ggplot(ggplot2::aes(x = month, y = n, color = platform)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(size = 2) +
    ggplot2::scale_color_brewer(palette = "Set2") +
    ggplot2::labs(title = title, x = "Month", y = "Number of Posts") +
    theme_rrm()
}

#' Forest plot for logistic regression coefficients
#'
#' @param model_summary A tidy broom summary of the logistic regression
#' @param title Plot title
#' @return A ggplot object
plot_forest <- function(model_summary,
                        title = "Predictors of Positive RRM Attitude (OR)") {
  model_summary |>
    dplyr::filter(term != "(Intercept)") |>
    ggplot2::ggplot(ggplot2::aes(
      x = estimate, y = stats::reorder(term, estimate),
      xmin = conf.low, xmax = conf.high
    )) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
    ggplot2::geom_pointrange(color = "#2c3e50") +
    ggplot2::labs(title = title, x = "Odds Ratio", y = "") +
    theme_rrm()
}

#' Save a ggplot to the exports directory
#'
#' @param plot A ggplot object
#' @param filename Filename (e.g., "engagement_boxplot.png")
#' @param width Width in inches
#' @param height Height in inches
#' @param dpi Resolution
save_plot <- function(plot, filename, width = 8, height = 6, dpi = 300) {
  path <- data_path("exports", filename)
  ggplot2::ggsave(path, plot, width = width, height = height, dpi = dpi)
  log_msg(glue::glue("Saved plot: {path}"))
  invisible(path)
}
