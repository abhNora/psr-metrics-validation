plot_type1_heatmap <- function(type1_summary,
                               sample_sizes,
                               num_variables) {
  df <- type1_summary %>%
    mutate(
      # enforce factor ordering
      N     = as.factor(N/2),
      p     = as.factor(p),
      label = sprintf("%.1f (%.1f)", phat, sd) # label as "phat (sd)"
    )
  
  ggplot(df, aes(x = p, y = N, fill = phat, label = label)) +
    geom_tile() +
    geom_text(size = 3) +
    scale_fill_gradient(
      low  = "white",
      high = "deepskyblue3",
      name = "Type I error (%)"
    ) +
    facet_grid(metric ~ ., scales = "free_y") +
    labs(
      x     = "Number of predictors (p)",
      y     = "Sample size (N)",
      title = "Empirical Type I Error Rates by Scenario"
    ) +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      strip.text      = element_text(face = "bold"),
      axis.text.x     = element_text(angle = 45, hjust = 1)
    )
}
