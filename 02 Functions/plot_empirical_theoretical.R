#' Plot empirical vs theoretical densities by scenario
#'
#' For each scenario (defined by `N_metrics` and `p`), this function overlays
#' (i) the empirical kernel density estimate of the simulated metric values and
#' (ii) the corresponding theoretical density under the null.
#'
#' The output is a list of ggplot objects, one per scenario, which can be saved
#' or arranged into multi-panel figures.
#'
#' @param df_emp A data frame of empirical simulation results for one metric.
#'   Must contain `value`, `N_metrics`, `p`, and (for the subtitle) `N`,
#'   `n1_metrics`, `n2_metrics`.
#' @param df_theo A data frame of theoretical densities under the null.
#'   Must contain `x`, `density`, `N_metrics`, and `p`.
#' @param metric_name Character string used in plot titles/axis labels.
#'
#' @return A list of ggplot objects, one per `(N_metrics, p)` scenario.
#' @export
plot_empirical_theoretical <- function(df_emp, df2_theo, metricName){
  # Split dataframes by scenario
  df1_list <- df_emp %>%
    group_by(N_metrics, p) %>%
    group_split()
  
  df2_list <- df2_theo %>%
    group_by(N_metrics, p) %>%
    group_split()
  
  #  Iterate over both lists simultaneously
  plot_list <- map2(df1_list, df2_list, ~{
    
    # Get the N and p values for the current scenario for the title
    current_N <- .x$N_metrics[1]
    current_p <- .x$p[1]
    
    # ggplot code
    ggplot() +
      geom_density(
        data = .x, # .x is the current empirical data frame
        aes(x = value, 
            y = after_stat(density),
            fill = "Empirical",
            color = "Empirical",
            linetype = "Empirical"),
        alpha    = 0.5,
        adjust   = 1
      ) +
      geom_line(
        data = .y, # .y is the current theoretical data frame
        aes(x = x, 
            y = density,
            fill = "Theoretical",
            color = "Theoretical",
            linetype = "Theoretical"),
        linewidth = 0.9
      ) +
      
      # --- Manual Scales for Legend Control ---
      scale_color_manual(
        name = NULL,
        values = c("Empirical" = "royalblue3", "Theoretical" = "chocolate1")
      ) + 
      scale_fill_manual(
        name = NULL,
        values = c("Empirical" = "skyblue", "Theoretical" = "chocolate1")
      ) + 
      scale_linetype_manual(
        name = NULL, 
        values = c("Empirical" = "dashed", "Theoretical" = "solid")
      ) +

      # --- Labels and Title ---
      labs(
        title = paste0("Empirical vs. Theoretical Density for ", metricName), 
        subtitle = latex2exp::TeX(
          sprintf("N = %s, p = %s, $n_{OD}$ = %s, $n_{SD}$ = %s",
                  .x$N[1],
                  current_p,
                  .x$n1_metrics[1],
                  .x$n2_metrics[1])
        ),
        x = metricName,
        y = "Density"
      ) +
      
      # --- Theme and Legend Positioning ---
      theme_minimal() +
      theme(
        legend.position = "bottom",
        legend.direction = "horizontal"
      )
  })
  
  return(plot_list)
}
