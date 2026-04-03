plot_system <- function(system, before = 20, after = 20){

  short <- lapply(1:length(system), function(i){
    s <- system[[i]]
    data <- tibble(data = s$system[(81-before):(81+after),1]) %>%
      mutate(ID = i, t = -before:after,c = s$grid["c"], sd = s$grid["sd"], per = s$grid["per"])
  })

  data <- do.call(rbind, short)

  n_per_ID <- data %>% group_by(ID) %>% dplyr::summarise(n = n()) %>% pull(n) %>% first()

  plot_data <- data %>%
    mutate(sd = factor(as.character(sd), levels = rev(c("2", "1", "0.5", "0.25", "0")))) %>%
    arrange(desc(sd)) %>%
    mutate(plot_ID = rep(1:max(ID), each = n_per_ID))

  ggplot(plot_data, aes(x = t, y = data,
             color = sd,
             group = plot_ID)) +
    geom_vline(xintercept = 0) +
    geom_line(alpha=0.4) +
    scale_x_continuous(breaks = c(-15,-5,5,15)) +
    ylim(0,16) +
    scale_y_continuous(breaks = c(0,5,10,15)) +
    scale_color_okabe_ito() +
    labs(x = "Time-step", y = "System variable", col = "Std. Dev.") +
    facet_grid(paste("Sensitivity=", c) ~ paste("Perturabtion strength =", per)) +
    theme_pubr() +
    theme(legend.position = "top") +
    guides(colour = guide_legend(override.aes = list(alpha = 1)))

}
