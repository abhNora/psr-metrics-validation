#' Summarise empirical power for SPECKS across simulation scenarios
#'
#' This function computes Monte Carlo estimates of statistical power for SPECKS
#' by applying a Kolmogorov--Smirnov-type rejection rule at level `alpha` within
#' each scenario. For each `(N, p, xvar)` combination, it derives the critical
#' value using the effective sample size
#' `Neff = n1_metrics * n2_metrics / (n1_metrics + n2_metrics)` and the usual
#' two-sided KS constant `k_alpha = sqrt(-0.5 * log(alpha/2))`, yielding
#' `crit_ks = k_alpha / sqrt(Neff)`. Power is then estimated as the proportion of
#' Monte Carlo replicates with `value > crit_ks`. The function also reports a
#' confidence interval for the rejection probability via `stats::prop.test()`,
#' together with Monte Carlo precision summaries.
#'
#' @param df A data frame of SPECKS simulation results in long format. Must contain
#'   `value` (observed SPECKS), `N`, `p`, `n1_metrics`, `n2_metrics`, `N_metrics`,
#'   and `c_metrics`, as well as the scenario parameter column named by `xvar`
#'   (e.g., `delta`, `RDV`, `rho`, `xi`).
#' @param alpha Numeric significance level used to compute the (two-sided) KS
#'   rejection cutoff (default: 0.05).
#' @param xvar Character string giving the name of the scenario parameter column
#'   to group by (default: `"delta"`).
#'
#' @return A data frame with one row per `(N, p, xvar, n1_metrics, n2_metrics,
#'   N_metrics, c_metrics)` scenario, containing: `h_sim` (number of Monte Carlo
#'   replicates), `phat` (empirical power in %), `LCL`/`UCL` (confidence limits in %),
#'   `sd` (Monte Carlo standard deviation in %), and `CV` (coefficient of variation).
#' @export
summarize_stat_power_specks <- function(df, alpha = 0.05, xvar = "delta"){
  xvar <- rlang::sym(xvar)
  
  statPower <- df %>%
  mutate(
    Neff = n1_metrics * n2_metrics / (n1_metrics + n2_metrics),
    k_alpha = sqrt(-0.5 * log(alpha/2)),
    crit_ks = k_alpha / sqrt(Neff),
    specks_rej = as.integer(value > crit_ks)
  ) %>%
  dplyr::group_by(N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics) %>%
  summarise(
    h_sim = n(), 
    phat = mean(specks_rej) * 100,
    LCL = stats::prop.test(sum(specks_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[1] * 100,
    UCL = stats::prop.test(sum(specks_rej), h_sim, conf.level = 1 - 0.05, correct = FALSE)$conf.int[2] * 100,
    sd = sqrt((phat/100)*(1-(phat/100))/h_sim) * 100,
    CV = ifelse(phat == 0, NA, sd / phat),
    .groups = 'drop'
  ) %>%
  select(
    N, p, !!xvar, n1_metrics, n2_metrics, N_metrics, c_metrics, LCL, phat, UCL, sd, CV
  )
  
  return(statPower)
  
}
