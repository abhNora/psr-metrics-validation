#' Compute the pMSE null density for a grid of simulation scenarios
#'
#' For each scenario (row) in `df`, this function constructs a grid of `n_points`
#' values for the pMSE statistic and evaluates the corresponding theoretical null
#' density. Under the null, pMSE follows a scaled chi-square distribution with
#' degrees of freedom equal to `p` and scale factor
#' `((1 - c_metrics) * c_metrics) / N_metrics`.
#'
#' The output is returned in long format, with one density curve per scenario,
#' suitable for overlaying with empirical densities.
#'
#' @param df A data frame of scenario parameters. Must contain `N_metrics`,
#'   `p` (degrees of freedom), and `c_metrics` (synthetic proportion).
#' @param n_points Integer giving the number of grid points used to evaluate the
#'   density for each scenario (default: 10000).
#'
#' @return A data frame with the original scenario identifiers and additional
#'   columns `scaleFactor`, `x` (evaluation grid), and `density` (null density
#'   evaluated at `x`).
#' @export
pMSE_null_dens <- function(df, n_points = 10000) {
  # --- pMSE: scaled chi‐square PDF ---
  df_null <- df %>%
    mutate(
      scaleFactor = ((1 - c_metrics) * c_metrics) / N_metrics,
      xmax = stats::qchisq(0.9999999999, df = p) * scaleFactor
    ) %>%
    rowwise() %>%
    mutate(x = list(seq(
      from = 0,
      to = xmax,
      length.out = n_points
    ))) %>%
    ungroup() %>%
    unnest(cols = c(x)) %>%
    mutate(density = dchisq(x / scaleFactor, df = p) / scaleFactor)
  
  return(df_null)
  
}
