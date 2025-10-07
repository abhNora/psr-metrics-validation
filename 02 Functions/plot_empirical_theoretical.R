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
        aes(x = value, y = after_stat(density)),
        fill = "skyblue",
        color = "royalblue3",
        alpha    = 0.5,
        adjust   = 1
      ) +
      geom_line(
        data = .y, # .y is the current theoretical data frame
        aes(x = x, y = density),
        color = "chocolate1",
        linewidth = 1
      ) +
      labs(
        title = paste0("Empirical vs. Theoretical Density for ", metricName), 
        subtitle = paste0("N = ", .x$N[1], ", p = ", current_p),
        x = metricName,
        y = "Density"
      ) +
      theme_minimal()
  })
  
  return(plot_list)
}
