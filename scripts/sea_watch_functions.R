## Functions for use in the seawatch_ms.R script



## Custom labelling function
label_md <- function(x) {
  
  format(as.Date(x, origin = "2020-01-01"), "%b-%d")
  
}









## Function to calculate average wind speed, wind direction, and pressure
## over the observation period 
avg_windp <- function(dateinput) {
  
  ## Filter weather data to the specific date and times
  winddat <- schweather %>% 
    filter(date %in% dateinput) %>% 
    mutate(time = format(datetime,  format = "%H:%M:%S")) %>% 
    filter(time >= "03:00:00" & time < "19:15:00") %>% 
    select(-time)
    #filter(between(datetime, starttime, endtime))
  
  ## Convert degrees to radians
  ## Calculate the east-west and north-south components
  ## Get the average of the east and north components
  ## Recombine into one angle using arctan2
  ## Change back to degrees (if you want)
  dir.avg <- winddat %>% 
    mutate(dir_rad = wind.direction * pi / 180,
           dir_east = wind.speed * sin(dir_rad),
           dir_north = wind.speed * cos(dir_rad)) %>% 
    group_by(date) %>% 
    summarise(dir_east_mean = mean(dir_east, na.rm = T),
              dir_north_mean = mean(dir_north, na.rm = T)) %>% 
    mutate(dir_mean_rad = atan2(dir_east_mean, dir_north_mean),
           dir_mean_deg = (360 + dir_mean_rad * 180/pi) %% 360) %>% 
    select(date, dir_mean_deg)
  
  wind.spd <- winddat %>% 
    group_by(date) %>% 
    summarise(wind.speed = mean(wind.speed, na.rm = T),
              pressure = mean(pressure, na.rm = T))
  
  avgw <- left_join(dir.avg, wind.spd, by = "date") %>% 
    rename(wind.dir = dir_mean_deg)
  
  ## Return final value in degrees
  return(avgw)
  
}








####           Modelling functions            ####


## Create distributional structure model comparisons with a global model
## Tests Poisson, Negative Binomial, and a Zero-inflated Negative Binomial
distribution_test <- function(data, group, autocorrelated = FALSE) {
  
  ## Rename data
  birddat <- data
  
  
  ## Define base model form
  form <- count ~ year + doy + I(doy^2) + tsm + pressure + wind.speed + 
    wind.dir.cos + wind.dir.sin + obs.hours + (1 | observer)
  

  ## Species specific models with no autocorrelation
  if (group != "Seabirds" & autocorrelated == FALSE) {
    
    ## Run models
    poissont <- glmmTMB(form, data = birddat, family = poisson)
    nbinomt <- glmmTMB(form, data = birddat, family = nbinom2)
    zi.nbinomt <- glmmTMB(form, data = birddat, family = nbinom2, ziformula = ~1)
    
  }
  
  
  ## Autocorrelated species models
  if(group != "Seabirds" & autocorrelated == TRUE) {
    
    ## Add group and as.factor year for AR1
    birddat.a <- birddat %>%
      mutate(thegroup = factor(1),
             fact.year = factor(year.f, levels = 2016:2025))
    
    ## Update base model structure to add an AR(1) structure that accounts for temporal correlation among years
    form.autocor <- update(form, . ~ . + ar1(fact.year + 0 | thegroup))

    ## Run models
    poissont <- glmmTMB(form.autocor, data = birddat.a, family = poisson)
    nbinomt <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2)
    zi.nbinomt <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2, ziformula = ~1)
    
  }
  
  
  ## All marine bird models 
  if(group == "Seabirds") {
    
    ## Update base model structure to allow each species to have its own baseline count and temporal trend
    form.seabird <- update(form, . ~ . + (year | species))
    
    ## Run models
    poissont <- glmmTMB(form.seabird, data = birddat, family = poisson)
    nbinomt <- glmmTMB(form.seabird, data = birddat, family = nbinom2)
    zi.nbinomt <- glmmTMB(form.seabird, data = birddat, family = nbinom2, ziformula = ~1)
    
  }
  
  
  ## Define list of models
  models <- list(poissont, nbinomt, zi.nbinomt)

  ## Specify model names
  mod.names <- c('poisson', 'nbinom', 'nbinom+zi')

  ## Calculate AIC of each model
  aictab(cand.set = models, modnames = mod.names)
  
}








## Create a model to test the top distribution model for overdispersion, 
## zero-inflation, and temporal autocorrelation
model_tests <- function(data, group, distrib, autocorrelated = F) {
  
  ## Rename data
  birddat <- data 

  
  ## Define base model form
  form <- count ~ year + doy + I(doy^2) + tsm + pressure + wind.speed + 
    wind.dir.cos + wind.dir.sin + obs.hours + (1 | observer)
  
  
  ## Species specific models with no autocorrelation
  if (group != "Seabirds" & autocorrelated == FALSE) {
    
    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      top.mod <- glmmTMB(form, data = birddat, family = poisson)
    }
    
    if (paste(distrib) == "nbinom") {
      top.mod <- glmmTMB(form, data = birddat, family = nbinom2)
    }
    
    if (paste(distrib) == "nbinom+zi") {
      top.mod <- glmmTMB(form, data = birddat, family = nbinom2, 
                         ziformula = ~1)
    }
  }
  
  
  ## Autocorrelated species models
  if(group != "Seabirds" & autocorrelated == TRUE) {
    
    ## Add group and as.factor year for AR1
    birddat.a <- birddat %>% 
      mutate(thegroup = factor(1),
             fact.year = factor(year.f, levels = 2016:2025))
    
    ## Update base model structure to add an AR(1) structure that accounts for temporal correlation among years
    form.autocor <- update(form, . ~ . + ar1(fact.year + 0 | thegroup))
    
    
    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      top.mod <- glmmTMB(form.autocor, data = birddat.a, family = poisson)
    }
    
    if (paste(distrib) == "nbinom") {
      top.mod <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2)
    }
    
    if (paste(distrib) == "nbinom+zi") {
      top.mod <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2, ziformula = ~1)
    }
  }
  
  
  ## All marine bird models
  if(group == "Seabirds") {
    
    ## Update base model structure to allow each species to have its own baseline count and temporal trend
    form.seabird <- update(form, . ~ . + (year | species))

    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      top.mod <- glmmTMB(form.seabird, data = birddat, family = poisson)
    }
    
    if (paste(distrib) == "nbinom") {
      top.mod <- glmmTMB(form.seabird, data = birddat, family = nbinom2)
    }
    
    if (paste(distrib) == "nbinom+zi") {
      top.mod <- glmmTMB(form.seabird, data = birddat, family = nbinom2, ziformula = ~1)
    }
  }
  
    
  ## Test top model for overdispersion and zero-inflation
  sim.mod = simulateResiduals(top.mod, plot = T)
  testDispersion(sim.mod)
  testZeroInflation(sim.mod)
  
  ## Test for temporal autocorrelation
  ## Recalculate residuals because we have many obs/time interval
  sim.mod2 = recalculateResiduals(sim.mod, group = birddat$year)
  testTemporalAutocorrelation(sim.mod2, time = unique(birddat$year), plot = TRUE)
  
  ## Test for correlation between variables
  if(group == "Seabirds") {
    
    cor(birddat %>% select(-c(observer, species)), method = "pearson")
    
  } else {
    
    cor(birddat %>% select(-c(observer)), method = "pearson")
    
  }
  
}








## Run the full set of candidate models with the best distribution and return 
## the AICc table and top model. Top model is saved as an object to the GE.
dredge_count_models <- function(data, group, distrib, autocorrelated = FALSE) {
  
  ## Rename data
  birddat <- data
  
  
  ## Define base model form
  form <- count ~ year + doy + I(doy^2) + tsm + pressure + wind.speed + 
    wind.dir.cos + wind.dir.sin + obs.hours + (1 | observer)
  
  
  ## Species specific models with no autocorrelation
  if (group != "Seabirds" & autocorrelated == FALSE) {
    
    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      glo.mod <- glmmTMB(form, data = birddat, family = poisson, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom") {
      glo.mod <- glmmTMB(form, data = birddat, family = nbinom2, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom+zi") {
      glo.mod <- glmmTMB(form, data = birddat, family = nbinom2, ziformula = ~1, na.action = "na.fail")
    }
  }
  
  
  ## Autocorrelated species models
  if(group != "Seabirds" & autocorrelated == TRUE) {
    
    ## Add group and as.factor year for AR1
    birddat.a <- birddat %>% 
      mutate(thegroup = factor(1),
             fact.year = factor(year.f, levels = 2016:2025))
    
    ## Update base model structure to add an AR(1) structure that accounts for temporal correlation among years
    form.autocor <- update(form, . ~ . + ar1(fact.year + 0 | thegroup))

    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      glo.mod <- glmmTMB(form.autocor, data = birddat.a, family = poisson, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom") {
      glo.mod <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom+zi") {
      glo.mod <- glmmTMB(form.autocor, data = birddat.a, family = nbinom2, ziformula = ~1, na.action = "na.fail")
    }
  }
  
  
  ## All marine birds models
  if (group == "Seabirds") {
    
    ## Update base model structure to allow each species to have its own baseline count and temporal trend
    form.seabird <- update(form, . ~ . + (year | species))
    
    ## Run top candidate model
    if (paste(distrib) == "poisson") {
      glo.mod <- glmmTMB(form.seabird, data = birddat, family = poisson, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom") {
      glo.mod <- glmmTMB(form.seabird, data = birddat, family = nbinom2, na.action = "na.fail")
    }
    
    if (paste(distrib) == "nbinom+zi") {
      glo.mod <- glmmTMB(form.seabird, data = birddat, family = nbinom2, ziformula = ~1, na.action = "na.fail")
    }
  }
  
  
  ## Dredge
  modlist <- dredge(glo.mod, rank = "AICc", subset = dc(`cond(doy)`, `cond(I(doy^2))`))
  
  
  ## Model average
  avg_mod <- model.avg(modlist, fit = T)
  

  ## Rename to species and model and assign to GE
  assign(paste0(tolower(str_remove(paste(group), " ")), "_avgmod"), avg_mod,
         envir = .GlobalEnv)
  assign(paste0(tolower(str_remove(paste(group), " ")), "_modlist"), modlist,
         envir = .GlobalEnv)

}










## Calculate predictions for plotting
model_predictions <- function(model, data, groupname) {
  
  # d.plot <- as.data.frame(emmeans(model, "year",
  #                               at = list(year = sort(unique(data$year))),
  #                               type = "response",
  #                               data = data,
  #                               subset = "wrap:cond"))
  # 
  # d.plot %>% 
  #   mutate(group = groupname) %>% 
  #   select(group, everything())
  
  
  # Create a sequence of years to predict over
  year_seq = seq(min(data$year.f),
                 max(data$year.f),
                 by = 0.1)
  
  # Create a sequence of scaled years to predict over
  year_scale_seq = (year_seq - mean(data$year.f))/sd(data$year.f)
  
  # Create a reference dataset with all predictors set to zero (their scaled average value)
  pred_dat <- as_tibble(matrix(0,
                               nrow = length(year_seq),
                               ncol = ncol(data)))
  
  names(pred_dat) <- names(data)
  
  # Replace the year and scaled year values
  pred_dat <- pred_dat %>%
    mutate(year = year_scale_seq,
           year.f = year_seq)
  
  # Predict from the model averaged model
  pred <- predict(model,
                  newdata = pred_dat,
                  se.fit = T,
                  full = T,
                  re.form = NA,
                  type = "response")
  
  # Combine predictions
  pred_df <- pred_dat %>%
    mutate(fit = pred$fit,
           se = pred$se.fit,
           group = groupname) %>% 
    select(group, year, year.f, fit, se)
  
  
  return(pred_df)
  
}










## Calculate backtransformed percent change in daily counts on an annual time scale
btrans_dc <- function(model, data, groupname) {
  
  # s <- summary(model)
  # 
  # coefs <- s$coefmat.full
  # beta <- coefs["cond(year)", "Estimate"]
  # se <- coefs["cond(year)", "Adjusted SE"]
  # 
  # sd_year <- sd(data$year.f)
  # 
  # beta_year <- beta / sd_year
  # se_year   <- se   / sd_year
  # 
  # lower_beta_year <- (beta_year - 1.96 * se_year)
  # upper_beta_year <- (beta_year + 1.96 * se_year)
  # 
  # effect_year <- exp(beta_year)
  # 
  # lower_year <- exp(beta_year - 1.96 * se_year)
  # upper_year <- exp(beta_year + 1.96 * se_year)
  # 
  # pct <- (effect_year - 1) * 100
  # pct_low  <- (lower_year  - 1) * 100
  # pct_high <- (upper_year  - 1) * 100
  # 
  # df <- tibble(species = groupname,
  #              beta.est = beta_year,
  #              low.CI = lower_beta_year,
  #              upp.CI = upper_beta_year,
  #              percent.change = pct,
  #              perc.low.CI = pct_low,
  #              perc.upp.CI = pct_high)
  
  
  ## Save model summary
  s <- summary(model)
  
  ## Back transform the beta and get as one year change
  coefs <- s$coefmat.full
  beta <- coefs["cond(year)", "Estimate"]
  sd_year <- sd(data$year.f)
  beta_year <- beta/sd_year
  
  ## Get 95% CIs
  cis <- confint(model, full = TRUE)['cond(year)',]
  lower_year <- cis[1]/sd_year
  upper_year <- cis[2]/sd_year
  
  ## Calculate percent change
  annual_pct <- (exp(beta_year) - 1) * 100
  lower_pct <- (exp(lower_year) - 1) * 100
  upper_pct <- (exp(upper_year) - 1) * 100
  
  df <- tibble(species = groupname,
               beta.est = beta_year,
               low.CI = lower_year,
               upp.CI = upper_year,
               percent.change = annual_pct,
               perc.low.CI = lower_pct,
               perc.upp.CI = upper_pct)
  
  return(df)
  
}













## Test final model for issues
test_final_mod <- function(model, outlieryes = F) {
  
  ## Test top model for overdispersion and zero-inflation
  sim.mod = simulateResiduals(model, plot = T)
  # plot(sim.mod)
  testDispersion(sim.mod)
  testZeroInflation(sim.mod)
  
  ## Test for temporal autocorrelation
  ## Recalculate residuals because we have many obs/time interval
  sim.mod2 = recalculateResiduals(sim.mod, group = unique(twd$year))
  testTemporalAutocorrelation(sim.mod2, time = unique(twd$year), plot = TRUE)
  
  if (outlieryes == T) {
    testOutliers(sim.mod, type = "bootstrap")
  }
  
}







## Calculate marginal effects at the mean
calc_AME <- function(model, group) {
  
  output <- avg_slopes(model) %>% 
    as_tibble() %>% 
    mutate(species = paste(group)) %>% 
    select(species, term, estimate, conf.low, conf.high)
  
  return(output)
  
}




