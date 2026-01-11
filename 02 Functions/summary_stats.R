#' Compute descriptive summary statistics by scenario
#'
#' This helper computes a standard set of descriptive statistics for `value`
#' after grouping by all columns in `df` except the last one (which is assumed to
#' be the numeric column `value`). It is used to summarise the distribution of
#' simulation outputs across the scenario grid (e.g., by `N`, `p`, and `metric`).
#'
#' @param df A data frame in long format whose last column is the numeric outcome
#'   to be summarised (typically `value`). All preceding columns are treated as
#'   grouping variables.
#'
#' @return A data frame with one row per group and the following summary columns:
#'   `count`, `minimum`, `p25`, `mean`, `median`, `p75`, `maximum`, `variance`,
#'   `sd`, and `cv`.
#' @export
summary_stats <- function(df){
  # Compute summary stats
  summary_stats <- df %>%
    dplyr::group_by(across(all_of(names(df)[-length(names(df))]))) %>%
    dplyr::summarise(
      count    = dplyr::n(),
      minimum  = min(value),
      p25      = quantile(value, 0.25),
      mean     = mean(value),
      median   = median(value),
      p75      = quantile(value, 0.75),
      maximum  = max(value),
      variance = var(value),
      sd       = sd(value),
      cv       = sd(value) / mean(value),
      .groups  = "drop"
    )
  
  return(summary_stats)
  
}
