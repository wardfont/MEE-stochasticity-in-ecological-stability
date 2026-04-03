case_deseason <- function(case_plot, evi_ts, resid = T){

  data <- evi_ts %>%
    select(Index, all_of(case_plot), julian, state) %>%
    setNames(c("date", "data", "julian", "state")) %>%
    drop_na()

  season_m <- gam(data ~ s(julian),
                  data = data,
                  method = "REML",
                  knots = list(julian = c(0.5, 366.5)))

  season_m$residuals

  data_resid <- data %>%
    select(date, data, state) %>%
    mutate(data = season_m$residuals+season_m$coefficients[1])

  if(resid){
    return(data_resid)
  } else {
    return(data)
  }
}
