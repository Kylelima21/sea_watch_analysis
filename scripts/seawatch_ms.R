
#### Packages and Functions ----------------------------------------------------

## Packages
library(tidyverse)
library(lubridate)
library(scales)
library(lmerTest)
library(ggeffects)
library(DHARMa)
library(AICcmodavg)
library(lmtest)
library(glmmTMB)
library(MuMIn)
library(marginaleffects)
library(emmeans)
library(ggtext)

## Source custom functions
source("scripts/sea_watch_functions.R")





#### Read in Cleaned Data ------------------------------------------------------

## Read in the data for analysis
swdat <- tibble(read.csv("data/seawatch_cleaned_data_final.csv"))






#### Summary Stats -------------------------------------------------------------

## Number of days surveyed from 2016 - 2025 -- 725
survdays <- swdat %>% 
  mutate(filt = ifelse(count == 0 & obs.hours == 0, "rm", "keep")) %>% 
  filter(filt == "keep") %>% 
  distinct(date) %>% 
  nrow()
survdays


## Average days surveyed per year 2016 - 2025 -- 73
swdat %>% 
  mutate(filt = ifelse(count == 0 & obs.hours == 0, "rm", "keep")) %>% 
  filter(filt == "keep") %>% 
  select(date, year) %>% 
  distinct() %>% 
  mutate(daycount = 1) %>% 
  group_by(year) %>% 
  summarise(days = sum(daycount)) %>% 
  summarise(mean = mean(days),
            sd = sd(days))


## Total hours surveyed -- 2,787 hours
swdat %>% 
  select(date, obs.hours) %>% 
  distinct() %>% 
  summarise(time = sum(obs.hours))


## Number of observers -- 33 levels but 21 individuals collected data
swdat %>% 
  filter(!is.na(observer)) %>% 
  distinct(observer) %>% 
  arrange(observer) %>% 
  print(n = nrow(.))


## Total hours by season and mean hours per season
hps <- swdat %>% 
  select(year, date, obs.hours) %>% 
  distinct() %>% 
  group_by(year) %>% 
  summarise(total.effort = sum(obs.hours))
hps

hps %>% 
  summarise(mean = mean(total.effort),
            sd = sd(total.effort))


## Mean hours of effort per day for each season
swdat %>%  
  select(year, date, obs.hours) %>% 
  distinct() %>% 
  group_by(year) %>% 
  summarise(mean.daily.effort = mean(obs.hours))

swdat %>% 
  select(year, date, obs.hours) %>% 
  distinct() %>% 
  group_by(year) %>% 
  summarise(mean.daily.effort = mean(obs.hours)) %>% 
  summarise(mean = mean(mean.daily.effort))


## Totals by species
tbs <- swdat %>%
  group_by(species) %>%
  summarise(total.indiv = sum(count)) %>%
  arrange(species)

tbs %>% 
  arrange(-total.indiv) %>% 
  print(n = 20)

# write.csv(tbs, "outputs/species_totals.csv", row.names = F)
  




#### Format Data for Modelling -------------------------------------------------

## Read in species groupings file
sp.groups <- read.csv("outputs/species_groupings2.csv") 


## Format data, add in the species groupings, and clean covariate columns
twd <- swdat %>% 
  left_join(., sp.groups, by = "species") %>% 
  mutate(grouping2 = grouping,
         grouping2 = ifelse(species == "DCCO", "DC Cormorant", grouping2),
         grouping2 = ifelse(species == "COEI", "Common Eider", grouping2),
         grouping2 = ifelse(species == "COLO", "Common Loon", grouping2),
         grouping2 = ifelse(species == "LTDU", "LT Duck", grouping2),
         grouping2 = ifelse(species == "RBME", "RB Merganser", grouping2),
         grouping2 = ifelse(species == "WWSC", "WW Scoter", grouping2),
         grouping2 = ifelse(species == "BLSC", "Black Scoter", grouping2),
         grouping2 = ifelse(species == "SUSC", "Surf Scoter", grouping2),
         grouping2 = ifelse(species == "RTLO", "RT Loon", grouping2)) %>% 
  select(species, grouping, grouping2, grouping3, date:count, wind.speed, wind.dir, pressure, 
         start.time, observer) %>% 
  mutate(filt = ifelse(count == 0 & obs.hours == 0, "rm", "keep"),
         start.time = str_replace(start.time, "^(\\d)[:punct:]", "0\\1\\:"),
         start.time = ifelse(!is.na(start.time), paste0(start.time, ":00"), start.time),
         start.time = ifelse(!is.na(start.time), paste0("2000-01-01 ", start.time),
                              start.time),
         start.time = as_datetime(start.time),
         midnight = as_datetime("2000-01-01 00:00:00"),
         tsm = as.numeric(difftime(start.time, midnight, units = "hours")),
         doy = yday(date),
         wind.dir.cos = cos(wind.dir),
         wind.dir.sin = sin(wind.dir)) %>% 
  filter(filt == "keep") %>% 
  select(-c(filt, midnight)) %>% 
  ungroup()


  


#### Total Trend Modelling -----------------------------------------------------

### Clean data
## Remove non-species from seabird data        
wbd <- twd %>% 
  filter(grouping3 == "Seabirds") %>% 
  filter(species != "Scoter sp." & 
           species != "Cormorant sp." &
           species != "BLSC/SUSC" &
           species != "Loon sp." &
           species != "Alcid sp." &
           species != "Shearwater sp." &
           species != "Grebe sp." &
           species != "TBMU/COMU")


## Determine number of years each species was counted in
spyears <- wbd %>% 
  group_by(species, year) %>% 
  summarise(count = sum(count)) %>% 
  filter(count > 0) %>% 
  mutate(count = 1) %>% 
  group_by(species) %>% 
  summarise(years.detected = sum(count)) %>% 
  arrange(-years.detected)


## Create list of the species from all 10 years
tsplist <- spyears %>% 
  filter(years.detected == 10) %>% 
  select(species) %>% 
  as.list()


## Filter data to only those 14 species
seabird.dat <- wbd %>% 
  filter(species %in% tsplist$species) %>% 
  select(-c(grouping, grouping2, grouping3))


### Summary stats for results
## Total seabird count
seabird.dat %>% 
  group_by(species) %>% 
  summarise(count = sum(count)) %>% 
  arrange(-count) %>% 
  summarise(sum = sum(count))

## Total count by species
totcountsum <- seabird.dat %>% 
  group_by(species) %>% 
  summarise(total.count = sum(count)) %>% 
  arrange(-total.count)
totcountsum

## Total count by year
seabird.dat %>% 
  group_by(year) %>% 
  summarise(count = sum(count)) %>% 
  arrange(-count) %>% 
  summarise(mean = mean(count))

## Total count by species by year 
seabird.dat %>% 
  group_by(species, year) %>% 
  summarise(count = sum(count)) %>%
  arrange(-count) %>% 
  pivot_wider(names_from = year, values_from = count)

## Average count by species by year
meanspsum <- seabird.dat %>% 
  group_by(species, year) %>% 
  summarise(count = sum(count)) %>%
  arrange(-count) %>% 
  group_by(species) %>% 
  summarise(avg.count = mean(count)) %>% 
  arrange(-avg.count)
meanspsum

## Number of days counted on
seabird.dat %>% 
  group_by(species, date) %>% 
  summarise(count = sum(count)) %>% 
  filter(count > 0) %>% 
  mutate(dd = 1) %>% 
  group_by(species) %>% 
  summarise(detection.days = sum(dd)) %>% 
  arrange(-detection.days)

## Frequency (what percentage of days surveyed are each species seen)
freqtabsum <- seabird.dat %>% 
  group_by(species, date) %>% 
  summarise(count = sum(count)) %>% 
  filter(count > 0) %>% 
  mutate(dd = 1) %>% 
  group_by(species) %>% 
  summarise(detection.days = sum(dd)) %>% 
  arrange(-detection.days) %>% 
  mutate(freq = detection.days/survdays) %>% 
  select(species, freq)
freqtabsum 

## Create table for supplement (Table S1)
tabs1 <- left_join(freqtabsum, totcountsum, by = "species") %>% 
  left_join(., meanspsum, by = "species")

# write.csv(tabs1, "outputs/forpub/Table_S1.csv", row.names = F)


### Final cleaning for modelling
## Finalizing data for models by removing NAs
sbmd <- seabird.dat %>% 
  group_by(date, year, doy, tsm, species, total.obs.mins, obs.hours, wind.speed, 
           wind.dir.cos, wind.dir.sin, pressure, observer) %>% 
  summarise(count = sum(count)) %>% 
  na.omit(.) %>% 
  mutate(year.f = year)


### All marine birds model
## Data input
all.mb <- sbmd %>%
  ungroup() %>% 
  select(-c(date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

## Run model selection steps for all seabirds
distribution_test(all.mb, group = "Seabirds")
model_tests(all.mb, group = "Seabirds", distrib = "nbinom")
dredge_count_models(all.mb, group = "Seabirds", distrib = "nbinom") 
summary(seabirds_avgmod)
sw(seabirds_avgmod)["cond(year)"] ## No support for year trend





#### Species Trend Modelling ---------------------------------------------------

## Many species should have quadratic doy, see plot
sbmd %>% 
  filter(species == "COEI") %>% 
  ggplot(aes(x = doy, y = count)) +
  geom_point()

source("scripts/sea_watch_functions.R")
### Run model selection steps for each grouping
## Common Eider
coei.d <- sbmd %>%
  filter(species == "COEI") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(coei.d, group = "COEI")
model_tests(coei.d, group = "COEI", distrib = "nbinom+zi")
dredge_count_models(coei.d, group = "COEI", distrib = "nbinom+zi")
summary(coei_avgmod)
confint(coei_avgmod)
sw(coei_avgmod)["cond(year)"] ## No support for year trend

## Common Loon
colo.d <- sbmd %>%
  filter(species == "COLO") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(colo.d, group = "COLO")
model_tests(colo.d, group = "COLO", distrib = "nbinom")
dredge_count_models(colo.d, group = "COLO", distrib = "nbinom")
summary(colo_avgmod)
confint(colo_avgmod)
sw(colo_avgmod)["cond(year)"] ## No support for year trend

## Double-crested Cormorant
dcco.d <- sbmd %>%
  filter(species == "DCCO") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(dcco.d, group = "DCCO")
model_tests(dcco.d, group = "DCCO", distrib = "nbinom")
dredge_count_models(dcco.d, group = "DCCO", distrib = "nbinom")
summary(dcco_avgmod)
confint(dcco_avgmod)
sw(dcco_avgmod)["cond(year)"] ## Supported year trend

## Northern Gannet
noga.d <- sbmd %>%
  filter(species == "NOGA") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(noga.d, group = "NOGA")
model_tests(noga.d, group = "NOGA", distrib = "nbinom+zi")
dredge_count_models(noga.d, group = "NOGA", distrib = "nbinom+zi")
summary(noga_avgmod)
confint(noga_avgmod)
sw(noga_avgmod)["cond(year)"] ## No support for year trend

## Surf Scoter
susc.d <- sbmd %>%
  filter(species == "SUSC") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(susc.d, group = "SUSC")
model_tests(susc.d, group = "SUSC", distrib = "nbinom")
dredge_count_models(susc.d, group = "SUSC", distrib = "nbinom")
summary(susc_avgmod)
confint(susc_avgmod)
sw(susc_avgmod)["cond(year)"] ## No support for year trend

## White-winged Scoter
wwsc.d <- sbmd %>%
  filter(species == "WWSC") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(wwsc.d, group = "WWSC")
model_tests(wwsc.d, group = "WWSC", distrib = "nbinom")
dredge_count_models(wwsc.d, group = "WWSC", distrib = "nbinom")
summary(wwsc_avgmod)
confint(wwsc_avgmod)
sw(wwsc_avgmod)["cond(year)"] ## No support for year trend

## Black Scoter
blsc.d <- sbmd %>%
  filter(species == "BLSC") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(blsc.d, group = "BLSC")
model_tests(blsc.d, group = "BLSC", distrib = "nbinom")
dredge_count_models(blsc.d, group = "BLSC", distrib = "nbinom")
summary(blsc_avgmod)
confint(blsc_avgmod)
sw(blsc_avgmod)["cond(year)"] ## No support for year trend

## Great Cormorant
grco.d <- sbmd %>%
  filter(species == "GRCO") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(grco.d, group = "GRCO")
model_tests(grco.d, group = "GRCO", distrib = "nbinom")
dredge_count_models(grco.d, group = "GRCO", distrib = "nbinom")
summary(grco_avgmod)
confint(grco_avgmod)
sw(grco_avgmod)["cond(year)"] ## Supported year trend

## Red-breasted Merganser
rbme.d <- sbmd %>%
  filter(species == "RBME") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(rbme.d, group = "RBME")
model_tests(rbme.d, group = "RBME", distrib = "nbinom")
dredge_count_models(rbme.d, group = "RBME", distrib = "nbinom")
summary(rbme_avgmod)
confint(rbme_avgmod)
sw(rbme_avgmod)["cond(year)"] ## Supported year trend

## Red-throated Loon
rtlo.d <- sbmd %>%
  filter(species == "RTLO") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(rtlo.d, group = "RTLO")
model_tests(rtlo.d, group = "RTLO", distrib = "nbinom")
dredge_count_models(rtlo.d, group = "RTLO", distrib = "nbinom")
summary(rtlo_avgmod)
confint(rtlo_avgmod)
sw(rtlo_avgmod)["cond(year)"] ## Supported year trend

## Long-tailed Duck
ltdu.d <- sbmd %>%
  filter(species == "LTDU") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(ltdu.d, group = "LTDU")
model_tests(ltdu.d, group = "LTDU", distrib = "nbinom")
dredge_count_models(ltdu.d, group = "LTDU", distrib = "nbinom")
summary(ltdu_avgmod)
confint(ltdu_avgmod)
sw(ltdu_avgmod)["cond(year)"] ## No support for year trend

## Black Guillemot
blgu.d <- sbmd %>%
  filter(species == "BLGU") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(blgu.d, group = "BLGU")
model_tests(blgu.d, group = "BLGU", distrib = "nbinom")
dredge_count_models(blgu.d, group = "BLGU", distrib = "nbinom")
summary(blgu_avgmod)
confint(blgu_avgmod, full = T)
sw(blgu_avgmod)["cond(year)"] ## Supported year trend

## Red-necked Grebe
rngr.d <- sbmd %>%
  filter(species == "RNGR") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(rngr.d, group = "RNGR")
model_tests(rngr.d, group = "RNGR", distrib = "nbinom")
dredge_count_models(rngr.d, group = "RNGR", distrib = "nbinom")
summary(rngr_avgmod)
confint(rngr_avgmod)
sw(rngr_avgmod)["cond(year)"] ## Supported year trend

## Razorbill
razo.d <- sbmd %>%
  filter(species == "RAZO") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(year = scale(year),
         doy = scale(doy),
         tsm = scale(tsm),
         pressure = scale(pressure),
         wind.speed = scale(wind.speed),
         wind.dir.cos = scale(wind.dir.cos),
         wind.dir.sin = scale(wind.dir.sin),
         obs.hours = scale(obs.hours))

distribution_test(razo.d, group = "RAZO")
model_tests(razo.d, group = "RAZO", distrib = "nbinom")
dredge_count_models(razo.d, group = "RAZO", distrib = "nbinom")
summary(razo_avgmod)
# coefficients(razo_avgmod, full = T)['cond(year)']
# confint(razo_avgmod, full = TRUE)
#sw(razo_avgmod)["cond(year)"] ## No support for year trend




# Create a sequence of years to predict over
year_seq = seq(min(razo.d$year.f),
               max(razo.d$year.f),
               by = 0.1)

# Create a sequence of scaled years to predict over
year_scale_seq = (year_seq - mean(razo.d$year.f))/sd(razo.d$year.f)

# Create a reference dataset with all predictors set to zero (their scaled average value)
pred_dat <- as_tibble(matrix(0,
                             nrow = length(year_seq),
                             ncol = ncol(razo.d)))

names(pred_dat) <- names(razo.d)

# Replace the year and scaled year values
pred_dat <- pred_dat %>%
  mutate(year = year_scale_seq,
         year.f = year_seq)

# Predict from the model averaged model
pred <- predict(razo_avgmod,
                newdata = pred_dat,
                se.fit = T,
                full = T,
                re.form = NA,
                type = "response")

# Combine predictions
pred_df <- pred_dat %>%
  mutate(fit = pred$fit,
         se = pred$se.fit)

ggplot(data = pred_df,
       aes(x = year.f,
           y = fit)) +
  geom_ribbon(aes(ymin = fit - se,
                  ymax = fit + se),
              fill = "grey") +
  geom_line()





#### Trend Visualization -------------------------------------------------------

## Create a list of models to enter into the prediction looping function
avg_modlist.sp <- list(coei_avgmod, colo_avgmod, dcco_avgmod, noga_avgmod, susc_avgmod, 
                  wwsc_avgmod, blsc_avgmod, grco_avgmod, rbme_avgmod, rtlo_avgmod,
                  ltdu_avgmod, blgu_avgmod, rngr_avgmod, razo_avgmod)


## List the data frames for input to the looping function
datafr.sp <- list(coei.d, colo.d, dcco.d, noga.d, susc.d,
                  wwsc.d, blsc.d, grco.d, rbme.d, rtlo.d,
                  ltdu.d, blgu.d, rngr.d, razo.d)


## List of model names for the looping function
spnames = c("Somateria mollissima", "Gavia immer", "Nannopterum auritum", 
            "Morus bassanus", "Melanitta perspicillata", "Melanitta deglandi", 
            "Melanitta americana", "Phalacrocorax carbo", "Mergus serrator",
            "Gavia stellata", "Clangula hyemalis", "Cepphus grylle", 
            "Podiceps grisegena", "Alca torda")


## Looping the models through a custom ggpredict function to return a single df
modelpreds.sp <- pmap_dfr(list(avg_modlist.sp, datafr.sp, spnames), model_predictions)


## Calculate model predictions for all marine birds combined
modpred.all <- model_predictions(seabirds_avgmod, all.mb, "Seabirds")


## Combine into one dataset
modpred.all.comb <- rbind(modelpreds.sp, modpred.all) %>% 
  mutate(group = ifelse(group == "Seabirds", "All Marine Birds", group))


## Create a data frame that denotes which species trends are supported (year supported in model)
suptrnd <- data.frame(group = c("Seabirds" , "Somateria mollissima", "Gavia immer", "Nannopterum auritum", 
  "Morus bassanus", "Melanitta perspicillata", "Melanitta deglandi", 
  "Melanitta americana", "Phalacrocorax carbo", "Mergus serrator",
  "Gavia stellata", "Clangula hyemalis", "Cepphus grylle", 
  "Podiceps grisegena", "Alca torda"),
  supported = c("no", "no", "no", "yes", "no", "no", "no", "no", "yes", "yes", "no",
                "no", "no", "yes", "no")) %>% 
  mutate(group = ifelse(group == "Seabirds", "All Marine Birds", group))


## Join the supported trends with the emmeans predictions and style labels for plotting
modelpreds.sup <- left_join(modpred.all.comb, suptrnd, by = "group") %>% 
  mutate(facet_label = ifelse(supported == "yes", 
                              paste0("<i>", group, "</i> <span style='font-size:15pt;'><b>*</b></span>"), 
                              paste0("<i>", group, "</i>")),
         facet_label = ifelse(group == "All Marine Birds", "All Marine Birds", facet_label))


## Manipulate labels for facet panels
facet_labs <- modelpreds.sup %>%
  distinct(group, facet_label) %>%
  tibble::deframe()
facet_labs["BLANK"] <- ""


# ## Combine species datasets to use for plotting data points
# data.point.plot <- rbind(coei.d %>% mutate(group = "Somateria mollissima"), 
#                          colo.d %>% mutate(group = "Gavia immer"), 
#                          dcco.d %>% mutate(group = "Nannopterum auritum"), 
#                          noga.d %>% mutate(group = "Morus bassanus"), 
#                          susc.d %>% mutate(group = "Melanitta perspicillata"),
#                          wwsc.d %>% mutate(group = "Melanitta deglandi"), 
#                          blsc.d %>% mutate(group = "Melanitta americana"), 
#                          grco.d %>% mutate(group = "Phalacrocorax carbo"), 
#                          rbme.d %>% mutate(group = "Mergus serrator"), 
#                          rtlo.d %>% mutate(group = "Gavia stellata"),
#                          ltdu.d %>% mutate(group = "Clangula hyemalis"), 
#                          blgu.d %>% mutate(group = "Cepphus grylle"), 
#                          rngr.d %>% mutate(group = "Podiceps grisegena"), 
#                          razo.d %>% mutate(group = "Alca torda")) %>% 
#   left_join(., suptrnd, by = "group") %>%
#   mutate(facet_label = ifelse(supported == "yes", paste0("<i>", group, "</i> <span style='font-size:15pt;'><b>*</b></span>"),
#                               paste0("<i>", group, "</i>")),
#          sciname = factor(group, levels = c("Alca torda", "Cepphus grylle", "Clangula hyemalis",
#                                             "Gavia immer", "Gavia stellata", "Melanitta americana",
#                                             "Melanitta deglandi", "Melanitta perspicillata",
#                                             "Mergus serrator","Morus bassanus", "Nannopterum auritum",
#                                             "Phalacrocorax carbo", "Podiceps grisegena",
#                                             "Somateria mollissima")))


## Plotting
modelpreds.sup %>% 
  mutate(sciname = factor(group, levels = c("All Marine Birds", "BLANK", "Alca torda", "Cepphus grylle", "Clangula hyemalis",
                                          "Gavia immer", "Gavia stellata", "Melanitta americana",
                                          "Melanitta deglandi", "Melanitta perspicillata",
                                          "Mergus serrator","Morus bassanus", "Nannopterum auritum",
                                          "Phalacrocorax carbo", "Podiceps grisegena",
                                          "Somateria mollissima"))) %>% 
  ggplot(aes(x = year.f, y = fit, group = sciname)) + 
  geom_line() +
  #geom_point(aes(x = year, y = count, group = sciname), data = data.point.plot) +
  geom_ribbon(aes(ymin = fit - se, ymax = fit + se), alpha = 0.3) +
  facet_wrap(~sciname, scales = "free_y", drop = F, labeller = labeller(sciname = facet_labs)) +
  theme_bw() +
  labs(x = "Year", y = "Average daily count") +
  scale_x_continuous(breaks = seq(2016, 2025, 3)) +
  theme(panel.border = element_rect(linewidth = 0.5),
        panel.grid = element_blank(),
        plot.margin = unit(c(3, 3, 1, 1), "mm"),
        axis.text = element_text(size = 10),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
        axis.title = element_text(size = 11),
        strip.text = ggtext::element_markdown(size = 10),
        axis.title.x = element_text(margin = margin(15, 0, 3, 0)),
        axis.title.y = element_text(margin = margin(0, 15, 0, 3)),
  )


## Export plot
ggsave("outputs/forpub/sp_trends_fig.png", height = 7, width = 8.8,
       units = "in", dpi = 1200)




#..................................................#

## Table of model results
modelres.table <- pmap_dfr(list(avg_modlist.sp, datafr.sp, spnames), btrans_dc)

modelres.table

write.csv(modelres.table, "outputs/forpub/species_models_results_table.csv", row.names = F)






#### Migration Timing ----------------------------------------------------------

## Calculate abundance-weighted mean date for each year for each species
phendat <- sbmd %>% 
  ungroup() %>% 
  select(species, year, doy, count) %>% 
  group_by(species, year) %>% 
  summarize(w.mean.doy = weighted.mean(doy, count))

phen_dat <- read.csv("outputs/seabird_species_stats.csv") %>% 
  as_tibble() %>% 
  select(sci.name, species) %>% 
  left_join(phendat, ., by = "species") %>% 
  select(sci.name, species, year, w.mean.doy) %>% 
  rename(spcode = species,
         species = sci.name) %>% 
  mutate(species = as.factor(species))


#..................................................#

### Produce model and outputs for all waterbirds
## Create model with a random effect of species to account for psuedoreplication
m.all <- glmmTMB(w.mean.doy ~ year + (1 | species), data = phen_dat)
summary(m.all)
confint(m.all, 'year', level = 0.95, method = "wald")


## Change over study periods in total days
confint(m.all, 'year', level = 0.95, method = "wald")[,3] * (2025 - 2016)


## Check model residuals
sim.all = simulateResiduals(m.all, plot = T)


## Predict peak migration date from the model
predict.all <- ggpredict(m.all, terms = c("year")) %>%
  as.data.frame() %>% 
  mutate(group = "All Marine Birds") %>% 
  rename(year = x)


## Plot
# predict.all %>%
#   ggplot(aes(year, predicted)) +
#   geom_point(aes(year, w.mean.doy), data = phendat) +
#   geom_line() +
#   geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.3) +
#   labs(y = "Date", x = "Year") +
#   scale_y_continuous(labels = label_md, breaks = c(274, 288, 305, 319)) +
#   scale_x_continuous(breaks = seq(2016, 2025, 3)) +
#   theme_bw() +
#   theme(panel.grid = element_blank(),
#         axis.title.x = element_text(margin = margin(5, 0, 1, 0, "mm")),
#         axis.title.y = element_text(margin = margin(0, 5, 0, 1, "mm")))


## Export plot
# ggsave("outputs/forpub/seabird_mig_timing_trend.png", height = 5.7, width = 7,
#        units = "in", dpi = 1200)



#..................................................#

### Produce model and outputs for each focal species
## Create model with an interaction term of year*species
m.spp <- glmmTMB(w.mean.doy ~ year*species, data = phen_dat)
summary(m.spp)


## Check model residuals
sim.spp <- simulateResiduals(m.spp, plot = T)


## Test for differences in variance among groups
testCategorical(sim.spp, phen_dat$species)


## Now test how each species trend compares to a slope of 0
emms <- emtrends(m.spp, ~ species, var = "year")

emms2 <- confint(emms) %>% 
  arrange(-year.trend) %>% 
  as_tibble()


## Write out emms table for supplement
# write.csv(emms2, "outputs/forpub/species_emms_table.csv", row.names = F)


## Predict abundance-weighted mean date for each species from the model
predict.spp <- ggpredict(m.spp, terms = c("year", "species")) %>% 
  rename(year = x)


## Combine predictions for plotting into one dataset
pred.awm.comb <- rbind(predict.spp, predict.all)


## Create a data frame that denotes which species trends are supported (year supported in model)
supdatetrnd <- data.frame(group = c("All Marine Birds", "Somateria mollissima", "Gavia immer", "Nannopterum auritum", 
                                "Morus bassanus", "Melanitta perspicillata", "Melanitta deglandi", 
                                "Melanitta americana", "Phalacrocorax carbo", "Mergus serrator",
                                "Gavia stellata", "Clangula hyemalis", "Cepphus grylle", 
                                "Podiceps grisegena", "Alca torda"),
                          supported = c("yes", "no", "no", "no", "no", "no", "no", "no", "no", "no", "no",
                                        "yes", "no", "yes", "yes"))


## Join the supported trends with the predictions and style labels for plotting
mod.sup.join <- as.data.frame(left_join(pred.awm.comb, supdatetrnd, by = "group")) %>% 
  mutate(facet_label = ifelse(supported == "yes", 
                              paste0("<i>", group, "</i> <span style='font-size:15pt;'><b>*</b></span>"), 
                              paste0("<i>", group, "</i>")),
         facet_label = ifelse(group == "All Marine Birds", "All Marine Birds <span style='font-size:15pt;'><b>*</b></span>", facet_label))


## Manipulate labels for facet panels
facet_labs2 <- mod.sup.join %>%
  distinct(group, facet_label) %>%
  tibble::deframe()
facet_labs2["BLANK"] <- ""


## Make point data for plotting
amb.pd <- phen_dat %>% 
  mutate(sciname = "All Marine Birds") %>% 
  select(sciname, spcode, year, w.mean.doy)

phenplotd <- phen_dat %>% 
  rename(sciname = species) %>% 
  rbind(amb.pd) %>% 
  mutate(sciname = factor(sciname, levels = c("All Marine Birds", "BLANK", "Alca torda", "Cepphus grylle", "Clangula hyemalis",
                                            "Gavia immer", "Gavia stellata", "Melanitta americana",
                                            "Melanitta deglandi", "Melanitta perspicillata",
                                            "Mergus serrator","Morus bassanus", "Nannopterum auritum",
                                            "Phalacrocorax carbo", "Podiceps grisegena",
                                            "Somateria mollissima")))


## Plotting
mod.sup.join %>% 
  as_tibble() %>% 
  mutate(sciname = factor(group, levels = c("All Marine Birds", "BLANK", "Alca torda", "Cepphus grylle", "Clangula hyemalis",
                                            "Gavia immer", "Gavia stellata", "Melanitta americana",
                                            "Melanitta deglandi", "Melanitta perspicillata",
                                            "Mergus serrator","Morus bassanus", "Nannopterum auritum",
                                            "Phalacrocorax carbo", "Podiceps grisegena",
                                            "Somateria mollissima"))) %>%
  ggplot(aes(x = year, y = predicted, group = sciname)) + 
  geom_point(aes(year, w.mean.doy), data = phenplotd) + 
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.3) +
  geom_line() +
  facet_wrap(~sciname, drop = F, labeller = labeller(sciname = facet_labs2)) +
  theme_bw() +
  labs(y = "Date", x = "Year") +
  scale_y_continuous(labels = label_md, breaks = c(274, 288, 305, 319)) +
  scale_x_continuous(breaks = seq(2016, 2025, 3)) +
  theme(panel.border = element_rect(linewidth = 0.5),
        panel.grid = element_blank(),
        plot.margin = unit(c(3, 3, 1, 1), "mm"),
        axis.text = element_text(size = 10),
        axis.text.x = element_text(angle = 45, vjust = 1, hjust=1),
        axis.title = element_text(size = 11),
        strip.text = ggtext::element_markdown(size = 10),
        axis.title.x = element_text(margin = margin(15, 0, 3, 0)),
        axis.title.y = element_text(margin = margin(0, 15, 0, 3)),
  )


## Export plot
ggsave("outputs/forpub/species_mig_timing_trend.png", height = 7, width = 8,
       units = "in", dpi = 1200)



