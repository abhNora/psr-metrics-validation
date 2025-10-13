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
