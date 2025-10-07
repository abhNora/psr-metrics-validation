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



