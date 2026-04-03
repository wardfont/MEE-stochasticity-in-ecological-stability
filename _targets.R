#### stability-plus

source("./packages.R")
lapply(list.files("./R", full.names = TRUE), source)

tar_plan(

### Simulations

  length = 200, # length of timeseries
  start = c(8), # Initial value
  K = c(10), # Carrying capacity (theoretical maximum)
  c = c(0,1,2,2.6), # base stress
  per = c(1,2,4), # perturbation strength
  dur = c(1), # duration of perturbation
  rep = 1:50, # repetitions with same settings ## TODO change to 100 or more
  sd = c(0,0.5,1,2), # Standard deviation of noise

  tar_target(system,
             dynamic(start, length, K, c, sd, per, dur, rep),
             pattern = cross(start, K, c, sd, per, dur, rep),
             iteration = "list"),

  system_plot = plot_system(system, before = 20, after = 20),

### Simulations

  metric = c("ll"), #, "ow", "llrl"),
  AR = 1,
  n_pre = c(2,10),

  tar_target(simulation_results,
             simulation_calc_stab(system$system, metric,
                                  AR, n_pre, RL_window_width = 1,
                                  system$grid),
             pattern = cross(system, metric, n_pre, AR),
             iteration = "group"),
             
  intro_plot = plot_intro(system, simulation_results, before = 20, after = 20),

### Case study

  incl_months = 6:8,
  ## ref_years = 2016:2017,
  ## per_year = 2018,
  rec_years = 2019:2020,

  start_drought <- "2018-05-01",
  start_recovery <- "2019-05-01",

  tar_target(evi_file,
             "./data/combined-evi.rds",
             format = "file"),

  evi_ts = readRDS(evi_file) %>%
    fortify.zoo %>%
    as_tibble %>%
    mutate(Index = date(Index),
           julian = yday(Index),
           state = factor(case_when(Index < date(start_drought) ~ "pre",
                                    Index < date(start_recovery) ~ "end",
                                    Index >= date(start_recovery) ~ "post"))),

  case_plots = colnames(evi_ts %>% select(-Index, -julian, -state)),

  tar_target(case_system,
             case_deseason(case_plots, evi_ts, resid = T),
             pattern = map(case_plots),
             iteration = "list"),

  tar_target(case_results,
             case_calc_stab(case_system %>% filter(month(date) %in% incl_months), metric,
                            AR, rec_years, ID = case_plots),
             pattern = cross(map(case_system, case_plots), metric, AR),
             iteration = "group"),

  tar_target(case_results_cont,
           case_calc_stab_cont(case_system %>% filter(month(date) %in% incl_months), metric,
                          AR, rec_years, ID = case_plots),
           pattern = cross(map(case_system, case_plots), metric, AR),
           iteration = "group"),

  com = readRDS("./data/F.BE-NFI-com-data.rds") %>%
    dplyr::rename(ID = ID_plot) %>%
    as_tibble() %>%
    mutate(species_combinations = ifelse(species_combinations == "Quercus ind.",
                                         "Quercus sp.", as.character(species_combinations))),

  case_system_plot = plot_system_case(case_system, case_plots, extra = com, incl_months),
)
