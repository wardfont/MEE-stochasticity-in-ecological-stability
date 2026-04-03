resilience <- function(pre_end_post, metric = "ow", AR = FALSE, x){

  tryCatch({
    if(AR){
      model_RLx <- gls(data ~ relevel(state, ref = "end") + 1,
                       correlation = corAR1(form=~ t),
                       weights = varIdent(form = ~ 1|relevel(state, ref = "end")),
                       data = pre_end_post) # Resilience model has "end" as reference
      model_RLx_pre <- gls(data ~ relevel(state, ref = "pre") + 1,
                           correlation = corAR1(form=~ t),
                           weights = varIdent(form = ~ 1|relevel(state, ref = "pre")),
                           data = pre_end_post) # Resilience model has "pre" as reference
      model_RLx_post <- gls(data ~ relevel(state, ref = "post") + 1,
                            correlation = corAR1(form=~ t),
                            weights = varIdent(form = ~ 1|relevel(state, ref = "post")),
                            data = pre_end_post) # Resilience model has "post" as reference
    } else {
      model_RLx <- gls(data ~ relevel(state, ref = "end") + 1,
                       data = pre_end_post) # Resilience model has "end" as reference
      model_RLx_pre <- gls(data ~ relevel(state, ref = "pre") + 1,
                           data = pre_end_post) # Resilience model has "pre" as reference
      model_RLx_post <- gls(data ~ relevel(state, ref = "post") + 1,
                            data = pre_end_post) # Resilience model has "pre" as reference
    }

    if(metric == "ow"){

      D0 <- as.numeric(model_RLx_pre$coefficients[2])
      Dx <- as.numeric(model_RLx_pre$coefficients[3])

      RLx = (2*abs(D0))/(abs(D0) + abs(Dx)) - 1 # As calculated by Orwin & Wardle (2004)
      names(RLx) <- paste0("RL", x)
      RRLx <- NA
      names(RRLx) <- paste0("RRL", x)

      RLx_p <- summary(model_RLx)$tTable[2,4] # Change with difference between pre and post instead
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RLLx_p <- NA
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")

    } else if(metric == "ll"){

      PreDr <- as.numeric(model_RLx_pre$coefficients[1])
      Dr <- as.numeric(model_RLx$coefficients[1])
      PostDr <- as.numeric(model_RLx_post$coefficients[1])

      RLx <- (PostDr-Dr)/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      ## names(RRLx) <- paste0("RRL", x)

      RLx_p <- summary(model_RLx)$tTable[2,4]
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RRLx_p <- summary(model_RLx)$tTable[2,4]
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")
    } else if(metric == "llrl"){

      PreDr <- as.numeric(model_RLx_pre$coefficients[1])
      PostDr <- as.numeric(model_RLx_post$coefficients[1])

      RLx <- PostDr/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      ## names(RRLx) <- paste0("RRL", x)

      RLx_p <- summary(model_RLx_pre)$tTable[3,4]
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RRLx_p <- summary(model_RLx)$tTable[2,4]
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")
    }

    return(t(data.frame(RLx, RLx_p, RLx_AIC)))
  },
  error = function(e){

    if(metric == "ll"){
      PreDr <- pre_end_post %>% filter(state == "pre") %>% pull(data) %>% mean()
      Dr <- pre_end_post %>% filter(state == "end") %>% pull(data) %>% mean()
      PostDr <- pre_end_post %>% filter(state == "post") %>% pull(data) %>% mean()

      RLx <- (PostDr-Dr)/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      RLx_p <- 0
      RLx_AIC <- NA
    }

    return(t(data.frame(RLx, RLx_p, RLx_AIC)))

  })

}

resilience_cont <- function(pre_end_post, metric = "ow", AR = FALSE, x){
  
  tryCatch({
    if(AR){
      model_RLx <- gls(data ~ relevel(state, ref = "end") + 1,
                       correlation = corCAR1(form=~ t),
                       weights = varIdent(form = ~ 1|relevel(state, ref = "end")),
                       data = pre_end_post) # Resilience model has "end" as reference
      model_RLx_pre <- gls(data ~ relevel(state, ref = "pre") + 1,
                           correlation = corCAR1(form=~ t),
                           weights = varIdent(form = ~ 1|relevel(state, ref = "pre")),
                           data = pre_end_post) # Resilience model has "pre" as reference
      model_RLx_post <- gls(data ~ relevel(state, ref = "post") + 1,
                            correlation = corCAR1(form=~ t),
                            weights = varIdent(form = ~ 1|relevel(state, ref = "post")),
                            data = pre_end_post) # Resilience model has "post" as reference
    } else {
      model_RLx <- gls(data ~ relevel(state, ref = "end") + 1,
                       data = pre_end_post) # Resilience model has "end" as reference
      model_RLx_pre <- gls(data ~ relevel(state, ref = "pre") + 1,
                           data = pre_end_post) # Resilience model has "pre" as reference
      model_RLx_post <- gls(data ~ relevel(state, ref = "post") + 1,
                            data = pre_end_post) # Resilience model has "pre" as reference
    }
    
    if(metric == "ow"){
      
      D0 <- as.numeric(model_RLx_pre$coefficients[2])
      Dx <- as.numeric(model_RLx_pre$coefficients[3])
      
      RLx = (2*abs(D0))/(abs(D0) + abs(Dx)) - 1 # As calculated by Orwin & Wardle (2004)
      names(RLx) <- paste0("RL", x)
      RRLx <- NA
      names(RRLx) <- paste0("RRL", x)
      
      RLx_p <- summary(model_RLx)$tTable[2,4] # Change with difference between pre and post instead
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RLLx_p <- NA
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")
      
    } else if(metric == "ll"){
      
      PreDr <- as.numeric(model_RLx_pre$coefficients[1])
      Dr <- as.numeric(model_RLx$coefficients[1])
      PostDr <- as.numeric(model_RLx_post$coefficients[1])
      
      RLx <- (PostDr-Dr)/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      ## names(RRLx) <- paste0("RRL", x)
      
      RLx_p <- summary(model_RLx)$tTable[2,4]
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RRLx_p <- summary(model_RLx)$tTable[2,4]
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")
    } else if(metric == "llrl"){
      
      PreDr <- as.numeric(model_RLx_pre$coefficients[1])
      PostDr <- as.numeric(model_RLx_post$coefficients[1])
      
      RLx <- PostDr/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      ## names(RRLx) <- paste0("RRL", x)
      
      RLx_p <- summary(model_RLx_pre)$tTable[3,4]
      names(RLx_p) <- paste0("RL", x, "_p")
      ## RRLx_p <- summary(model_RLx)$tTable[2,4]
      ## names(RRLx_p) <- paste0("RRL", x, "_p")
      RLx_AIC <- AIC(model_RLx)
      names(RLx_AIC) <- paste0("RL", x, "_AIC")
    }
    
    return(t(data.frame(RLx, RLx_p, RLx_AIC)))
  },
  error = function(e){
    
    if(metric == "ll"){
      PreDr <- pre_end_post %>% filter(state == "pre") %>% pull(data) %>% mean()
      Dr <- pre_end_post %>% filter(state == "end") %>% pull(data) %>% mean()
      PostDr <- pre_end_post %>% filter(state == "post") %>% pull(data) %>% mean()
      
      RLx <- (PostDr-Dr)/PreDr # As calculated by Lloret et al. (2011)
      names(RLx) <- paste0("RL", x)
      ## RRLx <- Dpost/C # As calculated by Lloret et al. (2011)
      RLx_p <- 0
      RLx_AIC <- NA
    }
    
    return(t(data.frame(RLx, RLx_p, RLx_AIC)))
    
  })
  
}
