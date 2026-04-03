plot_intro <- function(system, simulation_results, before, after) {
  fuzzy <- as_tibble(simulation_results) %>%
    filter(metric == "ll", n_pre == 10) %>%
    mutate(i = row_number()) %>%
    filter(
      RS < 0.75,
      RS_p > 0.05,
      c == 0
    ) %>%
    select(i, per, sd, c, rep, RS, RS_p, RL3) %>%
    arrange(RS) %>%
    slice(2)

  middle <- as_tibble(simulation_results) %>%
    filter(metric == "ll", n_pre == 10) %>%
    mutate(i = row_number()) %>%
    filter(
      as.numeric(sd) %in% c(1),
      as.numeric(per) %in% c(1, 2)
    ) %>%
    mutate(RS_diff = abs(as.numeric(RS) - as.numeric(fuzzy$RS))) %>%
    select(i, per, sd, c, rep, RS, RS_p, RL3, RS_diff) %>%
    arrange(RS_diff) %>%
    slice(1)

  sharp <- as_tibble(simulation_results) %>%
    filter(
      metric == "ll",
      n_pre == 10
    ) %>%
    mutate(i = row_number()) %>%
    filter(sd == 0, per > 0) %>%
    mutate(RS_diff = abs(as.numeric(RS) - as.numeric(fuzzy$RS))) %>%
    select(i, per, sd, c, rep, RS, RS_p, RL3, RS_diff) %>%
    arrange(RS_diff) %>%
    slice(1)

  fuzzy_s <- system[[fuzzy$i]]
  fuzzy_data <- tibble(data = fuzzy_s$system[(81 - before):(81 + after), 1]) %>%
    mutate(ID = fuzzy$i, t = -before:after, c = fuzzy_s$grid["c"], sd = fuzzy_s$grid["sd"], per = fuzzy_s$grid["per"], scen = "High stochasticity, no perturbation")
  middle_s <- system[[middle$i]]
  middle_data <- tibble(data = middle_s$system[(81 - before):(81 + after), 1]) %>%
    mutate(ID = middle$i, t = -before:after, c = middle_s$grid["c"], sd = middle_s$grid["sd"], per = middle_s$grid["per"], scen = "Lower stochasticity, small perturbation")
  sharp_s <- system[[sharp$i]]
  sharp_data <- tibble(data = sharp_s$system[(81 - before):(81 + after), 1]) %>%
    mutate(ID = sharp$i, t = -before:after, c = sharp_s$grid["c"], sd = sharp_s$grid["sd"], per = sharp_s$grid["per"], scen = "No stochasticity, large perturbation")

  data <- rbind(fuzzy_data, middle_data, sharp_data) %>%
    mutate(scen = factor(scen, ordered = T, levels = c("High stochasticity, no perturbation", "Lower stochasticity, small perturbation", "No stochasticity, large perturbation")))


  sharp_text <- paste0("Resistance = ", round(as.numeric(sharp$RS), 2), "0\n", "Rel. resilience = ", round(as.numeric(sharp$RL3), 2))
  middle_text <- paste0("Resistance = ", round(as.numeric(middle$RS), 2), "\n", "Rel. resilience = ", round(as.numeric(middle$RL3), 2))
  fuzzy_text <- paste0("Resistance = ", round(as.numeric(fuzzy$RS), 2), "\n", "Rel. resilience = ", round(as.numeric(fuzzy$RL3), 2))
  text_data <- tibble(x = c(13, 13, 13), y = c(14, 12, 10), scen = c("High stochasticity, no perturbation", "Lower stochasticity, small perturbation", "No stochasticity, large perturbation"),
                      text = c(fuzzy_text, middle_text, sharp_text)) %>%
    mutate(scen = factor(scen, ordered = T, levels = c("High stochasticity, no perturbation", "Lower stochasticity, small perturbation", "No stochasticity, large perturbation")))

  rect_data <- tibble(start = c(-10.25, -0.25, 0.75), end = c(-0.75, 0.25, 4.25), state = c("Reference", "Perturbed", "Recovering")) %>%
    mutate(state = factor(state, ordered = T, levels = c("Reference", "Perturbed", "Recovering")))

  
  ggplot(data, aes(
    x = t, y = data,
    col = scen,
    group = ID
  )) +
    geom_vline(xintercept = 0) +
    geom_line() +
    scale_x_continuous(breaks = c(-15, -5, 5, 15)) +
    scale_y_continuous(breaks = c(0, 5, 10, 15)) +
    ylim(4, 15) +
    labs(x = "Time-step", y = "System variable", col = "Scenario", fill = "System state") +
    theme_pubr() +
    theme(legend.position = "right") +
    scale_color_okabe_ito(order = c(4, 3, 1)) +
    scale_fill_okabe_ito(order = c(5,7,8)) + 
    guides(colour = guide_legend(override.aes = list(alpha = 1))) +
    geom_label(data = text_data, aes(x = x, y = y, label = text, group = NULL), label.padding = unit(0.5, "lines")) +
    geom_rect(
      data = rect_data, aes(x = NULL, y = NULL, group = NULL, xmin = start, xmax = end, fill = state),
      ymin = 3.8, ymax = 4.2, colour = "black", size = 0.5, alpha = 0.5
    ) +
    theme(legend.position = "top")
}
