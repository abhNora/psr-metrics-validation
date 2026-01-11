#' Summarise empirical power for PO50 across simulation scenarios
#'
#' This function computes Monte Carlo estimates of statistical power for the PO50
#' test by applying the PO50 rejection rule at level `alpha` within each scenario.
#' For each `(N, p, xvar)` combination, it derives the null acceptance region by
#' mapping binomial quantiles for the number of correct classifications to the PO50
#' scale, and then estimates power as the proportion of Monte Carlo replicates that
#' fall outside this region. It also reports a confidence interval for the estimated
#' rejection probability via `stats::prop.test()`, together with Monte Carlo precision
#' summaries.
#'
#' @param df A data frame of PO50 simulation results in long format. Must contain
#'   `value` (observed PO50), `N`, `p`, `n1_metrics`, `n2_metrics`, `N_metrics`,
#'   and `c_metrics`, as well as the scenario parameter column named by `xvar`
#'   (e.g., `delta`, `RDV`, `rho`, `xi`).
#' @param alpha Numeric significance level used to compute the two-sided rejection
#'   cutoffs (default: 0.05).
#' @param xvar Character string giving the name of the scenario parameter column
#'   to group by (default: `"delta"`).
#'
#' @return A data frame with one row per `(N, p, xvar, n1_metrics, n2_metrics,
#'   N_metrics, c_metrics)` scenario, containing: `h_sim` (number of Monte Carlo
#'   replicates), `phat` (empirical power in %), `LCL`/`UCL` (confidence limits in %),
#'   `sd` (Monte Carlo standard deviation in %), and `CV` (coefficient of variation).
#' @export
summarize_stat_power_po50 <- function(df, alpha = 0.05, xvar = "delta"){
  xvar <- rlang::sym(xvar)
  
  statPower <- df %>%
    mutate(
      p0 = c_metrics^2 + (1 - c_metrics)^2,
      lower_k = stats::qbinom(alpha/2, N_metrics, p0),
      upper_k = stats::qbinom(1 - alpha/2, N_metrics, p0),
      lower_po = (100 * lower_k / N_metrics) - 50,
      upper_po = (100 * upper_k / N_metrics) - 50,
      po50_rej = as.integer(value < lower_po | value > upper_po)
    ) %>%
    dplyr::group_by(N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics) %>%
    summarise(
      h_sim = n(), 
      phat = mean(po50_rej) * 100,
      LCL = stats::prop.test(sum(po50_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[1] * 100,
      UCL = stats::prop.test(sum(po50_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[2] * 100,
      sd = sqrt((phat/100)*(1-(phat/100))/h_sim) * 100,
      CV = ifelse(phat == 0, NA, sd / phat),
      .groups = 'drop'
    ) %>%
    select(
      N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics, LCL, phat, UCL, sd, CV
    )
  
  return(statPower)
  
}
