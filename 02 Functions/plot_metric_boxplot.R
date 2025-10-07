plot_metric_boxplot <- function(df){
  # Generate one boxplot grid per metric
  plots <- purrr::map(levels(df$metric), function(m) {
    dfm <- dplyr::filter(df, metric == m) # filter df by metric
    lims <- range(dfm$value, na.rm = TRUE) # stablish the range
    
    ggplot2::ggplot(dfm, aes(x = "", y = value)) +
      ggplot2::geom_boxplot(outlier.size = 0.5, width = 0.8, fill = "lightgray") +
      ggplot2::facet_grid(N ~ p, scales = "fixed") +
      ggplot2::scale_y_continuous(limits = c(lims[1], lims[2])) +
      ggplot2::labs(
        title = paste("Distribution of", m),
        x     = NULL,
        y     = m
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        panel.spacing       = unit(0.4, "lines"),
        panel.border        = element_rect(color = "black", fill = NA),
        strip.text          = element_text(face = "bold"),
        axis.text.x         = element_blank(),
        axis.ticks.x        = element_blank(),
        panel.grid.major    = element_line(linewidth = 0.2)
      )
  })
  names(plots) <- levels(df$metric)
  
  return(plots)
}
