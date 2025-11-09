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
