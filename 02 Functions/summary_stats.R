summary_stats <- function(df){
  # Compute summary stats
  summary_stats <- df %>%
    dplyr::group_by(across(all_of(names(df)[-length(names(df))]))) %>%
    dplyr::summarise(
      count    = dplyr::n(),
      minimum  = min(value),
      p25      = quantile(value, 0.25),
      mean     = mean(value),
      median   = median(value),
      p75      = quantile(value, 0.75),
      maximum  = max(value),
      variance = var(value),
      sd       = sd(value),
      cv       = sd(value) / mean(value),
      .groups  = "drop"
    )
  
  return(summary_stats)
  
}
