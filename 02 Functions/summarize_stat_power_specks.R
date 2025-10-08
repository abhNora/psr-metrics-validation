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
