#' Compute the SPECKS null density for a grid of simulation scenarios
#'
#' For each scenario (row) in `df`, this function constructs an evaluation grid
#' for the Kolmogorov-Smirnov statistic and approximates the
#' corresponding null density for SPECKS. The null CDF is obtained from
#' `stats::psmirnov()` for the two-sample KS statistic, and the density is
#' computed numerically as a finite-difference derivative of that CDF. Small
#' negative values due to numerical artifacts are truncated at zero.
#'
#' The output is returned in long format, with one density curve per scenario,
#' suitable for overlaying with empirical densities.
#'
#' @param df A data frame of scenario parameters. Must contain the columns
#'   `N`, `p`, `n1_metrics`, `n2_metrics`, `N_metrics`, and `c_metrics`. Each row
#'   corresponds to one `(N_metrics, p)` scenario for which the null density is
#'   evaluated.
#' @param n_points Integer giving the number of grid points used to evaluate the
#'   density for each scenario over \eqn{[0,1]} (default: 10000).
#'
#' @return A data frame with the scenario identifiers and the additional columns
#'   `x` (grid of KS statistic values in \eqn{[0,1]}) and `density` (approximated
#'   null density evaluated at `x`).
#' @export
specks_null_dens <- function(df, n_points = 10000) {
  # -- SPECKS via numeric derivative of the exact CDF --
  df %>%
    purrr::pmap_dfr(function(N, p, n1_metrics, n2_metrics, N_metrics, c_metrics) {
      # -- SPECKS via numeric derivative of the exact CDF --
      # grid of d’s (KS-statistic) from 0..1
      x_ks <- seq(0, 1, length.out = n_points)
      # small step for central difference
      eps  <- x_ks[2] - x_ks[1]
      
      # exact CDF function from stats
      cdf_KS <- function(d) stats::psmirnov(d,
                                            sizes = c(n1_metrics, n2_metrics),
                                            exact = FALSE,
                                            simulate = FALSE)
      
      # approximate PDF = F'(d)
      dens_ks <- sapply(x_ks, function(d) {
        # clamp arguments to [0,1]
        up   <- min(d + eps, 1)
        down <- max(d - eps, 0)
        (cdf_KS(up) - cdf_KS(down)) / (up - down)
      })
      
      # now clamp tiny negative numerical artifacts
      dens_ks <- pmax(dens_ks, 0)
      
      specks_null <- tibble::tibble(
        N = N,
        p = p,
        n1_metrics = n1_metrics,
        n2_metrics = n2_metrics,
        N_metrics = N_metrics,
        c_metrics = c_metrics,
        x = x_ks,
        density = dens_ks
      )
      
    })
}
