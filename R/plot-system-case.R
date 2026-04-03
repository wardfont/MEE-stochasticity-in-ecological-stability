plot_system_case <- function(case_system, case_plots, extra, incl_months){

  IDed <- lapply(1:length(case_plots),function(i){

    s <- case_system[[i]]
    data <- s %>%
      mutate(ID = case_plots[i])

  })

  ex <- extra %>% filter(year(yearmon) == 2018,
                         month(yearmon) %in% c(8),
                         richness == 1) %>%
    mutate(spei6_class = case_when(spei6 >= -0.49 ~ "Near Normal",
                                   spei6 >= -0.99 ~ "Slightly dry",
                                   spei6 >= -1.49 ~ "Moderately dry",
                                   spei6 >= -1.99 ~ "Very dry",
                                   spei6 <= -2 ~ "Extremely dry")) %>%
    mutate(ID = as.character(ID))

  # chosen_sp <- ex %>%
  #   group_by(species_combinations) %>%
  #   summarise(number = n()) %>%
  #   filter(number >=50) %>%
  #   pull(species_combinations)
  
  chosen_sp <- ex %>%
    group_by(species_combinations) %>%
    filter(richness == 1) %>%
    summarise(number = n()) %>%
    pull(species_combinations)
  
  datas <- do.call(rbind, IDed)

  not_too_low <- datas %>% group_by(ID) %>% summarise(min = min(data)) %>%
    filter(min > 0) %>% pull(ID)

  Nas <- tibble(date = rep(c("2016-09-01",
                             "2017-09-01",
                             "2018-09-01",
                             "2019-09-01",
                             "2020-09-01"),
                           each = length(unique(datas$ID))),
                data = NA,
                state = NA,
                ID = rep(unique(datas$ID), 5))

 plot_data <- rbind(datas) %>%
    left_join(ex %>% select(species_combinations, ID), by = "ID") %>%
    filter(!is.na(species_combinations)) %>%
   filter(species_combinations %in% chosen_sp) %>%
   filter(ID %in% not_too_low)

  ggplot(plot_data %>%
       mutate(data = case_when(month(date) %in% incl_months ~ data,
                               T ~ NA)),
       aes(x = date, y = data, group = ID, col = species_combinations)) +
    geom_line(alpha=0.1) +
    ## facet_wrap(~ year(date),nrow = 1) +
    ## scale_x_continuous(breaks = c(160,200,240)) +
    ## scale_color_okabe_ito() +
    labs(x = NULL, y = "EVI", col = NULL) +
    theme_pubr() +
    theme(legend.position = "top") +
    guides(colour = guide_legend(override.aes = list(alpha = 1))) +
    facet_wrap(~ species_combinations) +
    theme(legend.position = "none")
}
