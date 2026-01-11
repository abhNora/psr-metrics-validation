#' Plot empirical power curves across scenarios
#'
#' For each `(N, p)` configuration, this function plots the empirical statistical
#' power (`phat`, in %) as a function of a scenario parameter (e.g., mean shift,
#' variance deflation, asymmetry, correlation). Curves are overlaid by `metric`
#' and displayed in a faceted grid with `N` in rows and `p` in columns.
#'
#' The output is a single ggplot object that can be printed, further styled, or
#' saved for inclusion in the manuscript.
#'
#' @param power_summary A data frame summarising empirical power.
#'   Must contain the columns `N`, `p`, `metric`, `phat`, and the parameter
#'   specified in `xvar`. The column referenced by `xvar` should be coercible to
#'   numeric.
#' @param param_title Character string used to label the x-axis and plot title
#'   (LaTeX is supported via `latex2exp::TeX()`, e.g., `"Mean shift ($\\\\Delta$)"`).
#' @param xvar Character string giving the name of the parameter column to plot
#'   on the x-axis (default: `"delta"`).
#'
#' @return A `ggplot` object.
#' @export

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
