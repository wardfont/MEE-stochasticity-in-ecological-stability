## test <- function(x){

##   evi_file <- "./data/combined-evi.rds"

## evi_mon <- readRDS(evi_file) %>%
##   fortify.zoo %>%
##   as_tibble %>%
##   mutate(yearmon = as.yearmon(Index)) %>%
##   filter(year(yearmon) %in% 2016:2020) %>%
##   select(-Index) %>%
##   group_by(yearmon) %>%
##   summarise(across(everything(), function(x){mean(x, na.rm=TRUE)})) %>%
##   fill(everything())

## plot_IDs <- colnames(eiv_mon)[-1]
## ## colnames(evi_mon) <- c("yearmon", paste0("data", seq(1:(dim(evi_mon)[2]-1))))

## ARed <- sapply(colnames(evi_mon)[-1], function(ID){
##   d <- evi_mon %>% select(yearmon, get("ID")) %>%
##     setNames(c("yearmon", "data"))
##   tryCatch({model_AR <-  gls(data ~ as.factor(month(yearmon)),
##                             correlation = corAR1(form=~ yearmon),
##                             data = d)
##            return(model_AR$residuals)},
##            error = function(e){return(rep(NA, length(d$yearmon)))})
## })

## res <- cbind(evi_mon %>% select(yearmon), as_tibble(ARed)) %>%
##   filter(month(yearmon) %in% months,
##          year(yearmon) %in% c(ref_years, per_year, rec_years)) %>%
##   mutate(state = case_when(year(yearmon) %in% ref_years ~ "pre",
##                            year(yearmon) == per_year ~ "end",
##                            year(yearmon) %in% rec_years ~ "post",
##                            T ~ NA))
## res <- res[,colSums(is.na(res))<nrow(res)]

## case_plots <- colnames(res %>% select(-yearmon, -state))

## case_system <- lapply(case_plots, function(case_plot){
##   res %>%
##     select(yearmon, get("case_plot"), state) %>%
##     setNames(c("date", "data", "state")) %>%
##     drop_na() %>%
##     mutate(state = as.factor(state))
## })

## case_results <- lapply(1:length(case_system), function(i){
##   case_plot <- case_plots[i]
##   system <- case_system[[i]]
##   case_calc_stab(system, metric = "ll",
##                  AR = 0, rec_years, ID = case_plot)
## })

## results <- do.call(rbind, case_results) %>%
##   as_tibble() %>%
##   mutate(RS = case_when(as.numeric(RS) > 2 | as.numeric(RS) < -2 ~ NA,
##                         T ~ RS))

## com = readRDS("./data/F.BE-NFI-com-data.rds") %>%
##   dplyr::rename(ID = ID_plot) %>%
##   as_tibble()

## case_RS_plot = plot_case_RS(results, metric_values = "ll", AR_value = 0,
##                             dot.alpha = 0.5, extra = com)
## case_RL_plot = plot_case_RL(case_results, metric_value = plot_metrics, AR_value = 0,
##                             dot.alpha = 0.5, extra = com, resilience = "RL2019")
## case_RL_split_plot = plot_case_RL_split(case_results, metric_value = plot_metrics, AR_value = 0,
##                                         dot.alpha = 0.5, extra = com, resilience = "RL2019")
## }
## model_RS <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    data = pre_end)
## model_RS_1 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(c(0), form=~ date, p = 1, q = 0),
##                    data = pre_end)
## model_RS_2 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(c(0, 0), form=~ date, p = 2, q = 0),
##                    data = pre_end)
## model_RS_3 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(c(0, 0, 0), form=~ date, p = 3, q = 0),
##                    data = pre_end)
## model_RS_4 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(c(0, 0, 0, 0), form=~ date, p = 4, q = 0),
##                    data = pre_end)
## model_RS_10 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(rep(0,10), form=~ date, p = 10, q = 0),
##                    data = pre_end)
## model_RS_30 <-  gls(data ~ relevel(state, ref = "pre") + 1,
##                    correlation = corARMA(rep(0,10), form=~ date, p = 10, q = 0),
##                    data = pre_end)


## anova(model_RS, model_RS_1)
## anova(model_RS_1, model_RS_2)
## anova(model_RS_2, model_RS_3)
## anova(model_RS_3, model_RS_4)
## anova(model_RS_4, model_RS_10)
## anova(model_RS_10, model_RS_30)
## anova(model_RS, model_RS_4)
## anova(model_RS, model_RS_10)
