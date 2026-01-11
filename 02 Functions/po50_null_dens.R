#' Compute the PO50 null density for a grid of simulation scenarios
#'
#' For each scenario (row) in `df`, this function constructs a grid of `n_points`
#' values on the percent-correct scale and evaluates the corresponding theoretical
#' null density for PO50. Under the null, the proportion correctly classified is
#' approximated by a normal distribution with mean
#' `po = c_metrics^2 + (1 - c_metrics)^2` and standard deviation
#' `sqrt(po * (1 - po) / N_metrics)`. The function returns the density on the
#' 0--100 scale and centers `x` by subtracting the null mean (so `x` is expressed
#' as a deviation from `poMean`).
#'
#' The output is returned in long format, with one density curve per scenario,
#' suitable for overlaying with empirical densities.
#'
#' @param df A data frame of scenario parameters. Must contain `N_metrics` and
#'   `c_metrics` (synthetic proportion).
#' @param n_points Integer giving the number of grid points used to evaluate the
#'   density for each scenario (default: 10000).
#'
#' @return A data frame with the original scenario identifiers and additional
#'   columns `po`, `poMean`, `poSd`, `x` (evaluation grid, centered at `poMean`),
#'   and `density` (null density evaluated at `x + poMean`).
#' @export
po50_null_dens <- function(df, n_points = 10000) {
  # --- PO50: Binomial mass on percent‐correct scale ---
  df_null <- df %>%
    mutate(
      po = c_metrics^2 + (1 - c_metrics)^2,
      poMean = 100 * po,
      poSd = 100 * sqrt(po * (1 - po) / N_metrics)
    ) %>%
    rowwise() %>%
    mutate(x = list(seq(
      from = 0,
      to = 100,
      length.out = n_points
    ))) %>%
    mutate(
      density = list(stats::dnorm(x, mean = poMean, sd = poSd))
    ) %>%
    unnest(cols = c(x, density)) %>%
    mutate(x = x - poMean)
  
  return(df_null)
  
}



