plot_type1_heatmap <- function(type1_summary,
                               sample_sizes,
                               num_variables) {
  
  # my_palette <- c("#FFFFFF", "#FFFFFF", "#9FCAA0", "#9AC5A0", "#96C0A1", 
  #                 "#91BCA1", "#8CB7A2", "#87B2A3", "#83ADA3", "#7EA8A4", 
  #                 "#79A3A4", "#759EA5", "#7099A5", "#6B95A6", "#6790A6", 
  #                 "#628BA6", "#5D86A7", "#5882A7", "#547DA8", "#4F78A8")
  
  my_palette <- c("#FFFFFF", "#FFFFFF", "#FDC27D", "#FDC27D", "#FCB972",
                  "#FCB167", "#FCA75D", "#FB9B54", "#FB8F4B", "#FA8043", 
                  "#FA7B51", "#F86E3C", "#F45B34", "#EF6548", "#E7563E", 
                  "#E34428", "#DC4331", "#CF2E1F", "#C91C16", "#B30000")
  
  
  df <- type1_summary %>%
    mutate(
      # enforce factor ordering
      N     = as.factor(n),
      p     = as.factor(p),
      label = sprintf("%.1f (%.1f)", phat, sd) # label as "phat (sd)"
    )
  
  ggplot(df, aes(x = p, y = N, fill = phat, label = label)) +
    geom_tile() +
    geom_text(size = 3) +
    scale_fill_gradientn(
      name = "Type I error (%)",
      limits = c(0, 100),
      colors = my_palette
    ) +
    facet_grid(metric ~ ., scales = "free_y") +
    labs(
      x     = "Number of variables (q)",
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
