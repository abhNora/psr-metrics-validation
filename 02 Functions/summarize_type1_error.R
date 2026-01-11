#' Summarise empirical Type I error for pMSE, SPECKS, and PO50 across scenarios
#'
#' Given a list of Monte Carlo simulation outputs (one element per scenario), this
#' function computes the empirical Type I error rate for each resemblance metric
#' by applying its corresponding rejection rule at significance level `alpha`.
#' For each scenario, it returns the estimated rejection probability (`phat`, in %),
#' a confidence interval from `stats::prop.test()`, and simple Monte Carlo precision
#' summaries.
#'
#' @param results A named list of simulation results, where each element corresponds
#'   to one scenario and contains the scenario parameters (`N`, `p`, `n1_metrics`,
#'   `n2_metrics`, `N_metrics`, `c_metrics`) and vectors of simulated metric values
#'   (`pMSE`, `specks`, `po50`).
#' @param alpha Numeric significance level used to compute rejection cutoffs
#'   (default: 0.05).
#'
#' @return A tibble with one row per `(scenario, metric)` combination, containing
#'   scenario identifiers (`N`, `p`, `n`, `n1`, `n2`), the metric name (`metric`),
#'   the empirical Type I error rate (`phat`, in %), confidence limits (`LCL`, `UCL`,
#'   in %), and Monte Carlo precision summaries (`sd`, `CV`).
#' @export
summarize_type1_error <- function(results, alpha = 0.05) {
  purrr::imap_dfr(results, function(sim, scenario) {
    # extract scenario parameters
    N  <- sim$N
    p  <- sim$p
    n1 <- sim$n1_metrics[1]
    n2 <- sim$n2_metrics[1]
    n  <- sim$N_metrics[1]
    c0 <- sim$c_metrics[1]
    
    
    # thresholds for pMSE (scaled chi-square)
    scale_fac <- ((1 - c0) * c0) / n
    upper_p   <- stats::qchisq(1 - alpha, df = p) * scale_fac
    
    # threshold for SPECKS (asymptotic KS)
    Neff    <- n1 * n2 / (n1 + n2)
    k_alpha <- sqrt(-0.5 * log(alpha/2))
    crit_ks <- k_alpha / sqrt(Neff)
    
    # thresholds for PO50 (Binomial on percent scale)
    p0       <- c0^2 + (1 - c0)^2 # P(correct by chance)
    lower_k  <- stats::qbinom(alpha/2, n, p0)
    upper_k  <- stats::qbinom(1 - alpha/2, n, p0)
    lower_po <- (100 * lower_k / n) - 50
    upper_po <- (100 * upper_k / n) - 50
    
    # number of replicates
    R <- length(sim$pMSE)
    
    # compute reject indicator vectors
    rej_list <- list(
      pMSE   = sim$pMSE   > upper_p,
      specks = sim$specks > crit_ks,
      po50   = sim$po50   < lower_po | sim$po50   > upper_po
    )
    
    # summarize each metric
    purrr::imap_dfr(rej_list, function(rej, metric) {
      r_num <- as.integer(rej)
      phat  <- mean(r_num) * 100
      pt   <- stats::prop.test(sum(r_num), R, conf.level = 1 - alpha, correct = FALSE)
      lcl   <- pt$conf.int[1] * 100
      ucl   <- pt$conf.int[2] * 100
      sdv <- sqrt((phat/100)*(1-(phat/100))/10000) * 100
      cv    <- sdv / phat
      
      tibble::tibble(
        N       = N,
        p       = p,
        n       = n,
        n1      = n1,
        n2      = n2,
        metric  = metric,
        LCL     = lcl,
        phat    = phat,
        UCL     = ucl,
        sd      = sdv,
        CV      = cv
      )
    })
  })
}
