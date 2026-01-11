plot_power_evolution <- function(power_summary, param_title, xvar = "delta") {
  
  power_summary <- power_summary %>% mutate(!!xvar := as.numeric(.data[[xvar]]))
  
  ggplot(power_summary, aes_string(x = xvar, y = "phat", color = "metric",
                                   shape = "metric", group = "metric")) +
    geom_line(linewidth = 0.4, alpha = 0.6) +
    geom_point(size = 1.6, alpha = 0.8) +
    facet_grid(N ~ p, 
               labeller = labeller(.rows = label_both, p = function(x) paste0("q: ", x))) +
    labs(
      x = latex2exp::TeX(param_title),
      y = "Power (%)",
      color = "Metric",
      shape = "Metric",
      title = latex2exp::TeX(paste("Empirical Power by", param_title))
    ) +
    theme_minimal() +
    theme(
      strip.text = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.title = element_blank() 
    )
}
