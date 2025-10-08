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
