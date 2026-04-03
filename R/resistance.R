resistance <- function(pre_end, metric, AR){

  tryCatch({
    if(AR){
      model_RS <- gls(data ~ relevel(state, ref = "pre") + 1,
                      correlation = corAR1(form=~ t),
                      weights = varIdent(form = ~ 1|relevel(state, ref = "pre")),
                      data = pre_end)
    } else {
      model_RS <- gls(data ~ relevel(state, ref = "pre") + 1,
                      data = pre_end)
    }

    C <- as.numeric(model_RS$coefficients[1]) # Control is intercept of "pre"
    D0 <- as.numeric(model_RS$coefficients[2]) # Difference after perturbation is effect size of "end"

    if(metric == "ow"){
      RS <- 1- (2*abs(D0))/(C+abs(D0)) # As caluclated by Orwin and Wardle 2004
    } else if(metric == "ll" | metric == "llrl"){
      RS <- (C+D0)/C # As caluclated by Lloret et al. (2011)
    }

    RS_p <- summary(model_RS)$tTable[2,4] # Significance of effect "end"
    RS_AIC <- AIC(model_RS)

    return(c(RS = RS,
             RS_p = RS_p,
             RS_AIC = RS_AIC))

  },
  error = function(e){

    C <- pre_end %>% filter(state == "pre") %>% pull(data) %>% mean()
    D0 <- (pre_end %>% filter(state == "end") %>% pull(data) %>% mean())-C

    if(metric == "ll"){
      RS <- (C+D0)/C
      RS_p <- 0
      RS_AIC <- NA
    }

    return(c(RS = RS,
             RS_p = RS_p,
             RS_AIC = RS_AIC))

  })
}

resistance_cont <- function(pre_end, metric, AR){
  
  tryCatch({
    if(AR){
      model_RS <- gls(data ~ relevel(state, ref = "pre") + 1,
                      correlation = corCAR1(form=~ t),
                      weights = varIdent(form = ~ 1|relevel(state, ref = "pre")),
                      data = pre_end)
    } else {
      model_RS <- gls(data ~ relevel(state, ref = "pre") + 1,
                      data = pre_end)
    }
    
    C <- as.numeric(model_RS$coefficients[1]) # Control is intercept of "pre"
    D0 <- as.numeric(model_RS$coefficients[2]) # Difference after perturbation is effect size of "end"
    
    if(metric == "ow"){
      RS <- 1- (2*abs(D0))/(C+abs(D0)) # As caluclated by Orwin and Wardle 2004
    } else if(metric == "ll" | metric == "llrl"){
      RS <- (C+D0)/C # As caluclated by Lloret et al. (2011)
    }
    
    RS_p <- summary(model_RS)$tTable[2,4] # Significance of effect "end"
    RS_AIC <- AIC(model_RS)
    
    return(c(RS = RS,
             RS_p = RS_p,
             RS_AIC = RS_AIC))
    
  },
  error = function(e){
    
    C <- pre_end %>% filter(state == "pre") %>% pull(data) %>% mean()
    D0 <- (pre_end %>% filter(state == "end") %>% pull(data) %>% mean())-C
    
    if(metric == "ll"){
      RS <- (C+D0)/C
      RS_p <- 0
      RS_AIC <- NA
    }
    
    return(c(RS = RS,
             RS_p = RS_p,
             RS_AIC = RS_AIC))
    
  })
}
