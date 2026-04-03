simulation_calc_stab <- function(system, metric, AR = FALSE,
                                 n_pre, RL_window_width, grid){

  result <- tryCatch({
    system_t <- system %>% rownames_to_column() %>%
      mutate(t = as.numeric(rowname)) %>%
      select(-rowname)

    pre <- system_t %>% filter(state == "pre") %>% slice_tail(n = n_pre) # Pick n last pre states
    end <- system_t %>% filter(state == "end") # Pick lowest
    pre_end <- rbind(pre, end)

    RS <- resistance(pre_end = pre_end, metric = metric, AR = AR)

    RL_steps <- (1+RL_window_width):(5-RL_window_width)
    RLs <- lapply(RL_steps, function(x){ # RLs with differing lag before measuring
      post <- system_t %>% filter(state == "post") %>%
        slice((x-RL_window_width):(x+RL_window_width)) # Take "post" after x timesteps
      pre_end_post <- rbind(pre_end, post)
      resilience(pre_end_post, metric = metric, AR = AR, x)
    })
    RL_df <- t(do.call(cbind, RLs))
    RL <- RL_df[,"RLx"] ## Select RRL instead
    RL_p <- RL_df[,"RLx_p"]
    names(RL_p) <- paste0(names(RL), "_p")
    RL_AIC <- RL_df[,"RLx_AIC"]
    names(RL_AIC) <- paste0(names(RL), "_AIC")

    return(c(RS, RL, RL_p, RL_AIC,
             n_pre = n_pre, AR = AR, grid,
             RL_window_width = RL_window_width,
             fault = "FALSE", metric = metric))
  },
  error = function(e){
    return(c(n_pre = n_pre, AR = AR, grid,
             RL_window_width = RL_window_width,
             fault = "TRUE", metric = metric))
  })
}

case_calc_stab <- function(system, metric, AR = FALSE,
                           rec_years, ID){

  result <- tryCatch({
    system_t <- system %>% rownames_to_column() %>%
      mutate(t = date) %>%
      select(-rowname)

    pre <- system_t %>% filter(state == "pre")
    end <- system_t %>% filter(state == "end") # Pick lowest
    pre_end <- rbind(pre, end)

    RS <- resistance(pre_end, metric, AR = AR)

    RLs <- lapply(rec_years, function(year){ # RLs with differing lag before measuring
      post <- system_t %>% filter(state == "post" & year(date) == year)
      pre_end_post <- rbind(pre_end, post)
      resilience(pre_end_post, metric = metric, AR = AR, year)
    })
    RL_df <- t(do.call(cbind, RLs))
    RL <- RL_df[,"RLx"]
    RL_p <- RL_df[,"RLx_p"]
    names(RL_p) <- paste0(names(RL), "_p")
    RL_AIC <- RL_df[,"RLx_AIC"]
    names(RL_AIC) <- paste0(names(RL), "_AIC")

    return(c(ID = ID, RS, RL, RL_p, RL_AIC,
             AR = AR, fault = "FALSE", metric = metric))
  },
  error = function(e){
    return(c(fault = "TRUE"))
  })

}

case_calc_stab_cont <- function(system, metric, AR = FALSE,
                           rec_years, ID){
  
  result <- tryCatch({
    system_t <- system %>% rownames_to_column() %>%
      mutate(t = date) %>%
      select(-rowname)
    
    pre <- system_t %>% filter(state == "pre")
    end <- system_t %>% filter(state == "end") # Pick lowest
    pre_end <- rbind(pre, end)
    
    RS <- resistance_cont(pre_end, metric, AR = AR)
    
    RLs <- lapply(rec_years, function(year){ # RLs with differing lag before measuring
      post <- system_t %>% filter(state == "post" & year(date) == year)
      pre_end_post <- rbind(pre_end, post)
      resilience_cont(pre_end_post, metric = metric, AR = AR, year)
    })
    RL_df <- t(do.call(cbind, RLs))
    RL <- RL_df[,"RLx"]
    RL_p <- RL_df[,"RLx_p"]
    names(RL_p) <- paste0(names(RL), "_p")
    RL_AIC <- RL_df[,"RLx_AIC"]
    names(RL_AIC) <- paste0(names(RL), "_AIC")
    
    return(c(ID = ID, RS, RL, RL_p, RL_AIC,
             AR = AR, fault = "FALSE", metric = metric))
  },
  error = function(e){
    return(c(fault = "TRUE"))
  })
  
}
