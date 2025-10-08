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
