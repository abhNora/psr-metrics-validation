#' Summarise empirical power for pMSE across simulation scenarios
#'
#' This function computes Monte Carlo estimates of statistical power for the pMSE
#' test by applying the chi-square rejection rule at level `alpha` within each
#' scenario. For each `(N, p, xvar)` combination, it reports the estimated power
#' (`phat`, in %), a confidence interval based on `stats::prop.test()`, and
#' simple Monte Carlo precision summaries (standard deviation and coefficient of
#' variation).
#'
#' @param df A data frame of pMSE simulation results in long format. Must contain
#'   `value` (observed pMSE), `N`, `p`, `n1_metrics`, `n2_metrics`, `N_metrics`,
#'   and `c_metrics`, as well as the scenario parameter column named by `xvar`
#'   (e.g., `delta`, `RDV`, `rho`).
#' @param alpha Numeric significance level used to compute the rejection cutoff
#'   (default: 0.05).
#' @param xvar Character string giving the name of the scenario parameter column
#'   to group by (default: `"delta"`).
#'
#' @return A data frame with one row per `(N, p, xvar, n1_metrics, n2_metrics,
#'   N_metrics, c_metrics)` scenario, containing: `h_sim` (number of Monte Carlo
#'   replicates), `phat` (empirical power in %), `LCL`/`UCL` (confidence limits in %),
#'   `sd` (Monte Carlo standard deviation in %), and `CV` (coefficient of variation).
#' @export
summarize_stat_power_pMSE <- function(df, alpha = 0.05, xvar = "delta"){
  xvar <- rlang::sym(xvar)
  
  statPower <- df %>%
    mutate(
      scale_fac = ((1 - c_metrics) * c_metrics) / N_metrics,
      upper_p = stats::qchisq(1 - alpha, df = p) * scale_fac,
      pMSE_rej = as.integer(value > upper_p)
    ) %>%
    dplyr::group_by(N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics) %>%
    summarise(
      h_sim = n(), 
      phat = mean(pMSE_rej) * 100,
      LCL = stats::prop.test(sum(pMSE_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[1] * 100,
      UCL = stats::prop.test(sum(pMSE_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[2] * 100,
      sd = sqrt((phat/100)*(1-(phat/100))/h_sim) * 100,
      CV = ifelse(phat == 0, NA, sd / phat),
      .groups = 'drop'
    ) %>%
    select(
      N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics, LCL, phat, UCL, sd, CV
    )
  
  return(statPower)
  
}
