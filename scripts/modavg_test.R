## Packages
library(tidyverse)
library(glmmTMB)
library(DHARMa)
library(MuMIn)
library(emmeans)

## Read in data
birddat <- read.csv("data/testdata.csv")

### Common Eider Example
## Clean data for modeling
birddattest <- birddat %>%
  filter(species == "COEI") %>%
  ungroup() %>% 
  select(-c(species, date, total.obs.mins)) %>%
  na.omit(.) %>% 
  mutate(pressure = scale(pressure),
         wind.speed = scale(wind.speed))



## Test poisson model
mod.p <- glmmTMB(count ~ scale(year) + scale(tsm) + scale(doy) + I(scale(doy)^2) + 
                     pressure + scale(wind.speed) + 
                     scale(wind.dir.cos) + scale(wind.dir.sin) + scale(obs.hours) +
                     (1 | observer), data = birddattest, family = poisson)

sim.mod.p = simulateResiduals(mod.p, plot = T)
testDispersion(sim.mod.p)
testZeroInflation(sim.mod.p)

# pressure + scale(wind.speed) + 
#   scale(wind.dir.cos) + scale(wind.dir.sin) + scale(obs.hours) +

## Test nbinom model with zero inflation - much better
mod.b <- glmmTMB(count ~ scale(year) + scale(tsm) + scale(doy) + I(scale(doy)^2) +
                   scale(wind.dir.cos) + scale(wind.dir.sin) + scale(obs.hours) +
                   wind.speed + pressure +
                   (1 | observer), data = birddattest, family = nbinom2,
                   ziformula = ~1, na.action = "na.fail")

sim.mod.b = simulateResiduals(mod.b, plot = T)
testDispersion(sim.mod.b)
testZeroInflation(sim.mod.b)

## Test for temporal autocorrelation
sim.mod2 = recalculateResiduals(sim.mod.b, group = unique(birddattest$year))
testTemporalAutocorrelation(sim.mod2, time = unique(birddattest$year), plot = TRUE)

## Test for correlation
cor(birddattest %>% select(-observer))

## Dredge now ensuring that the quadratic effect only shows up with regular effect of day of year (doy)
modlist <- dredge(mod.b, rank = "AICc", subset = dc(`cond(scale(doy))`, `cond(I(scale(doy)^2))`))

## Model average
avg_mod <- model.avg(modlist, fit = T)
summary(avg_mod)
coefficients(avg_mod, full = TRUE)
confint(avg_mod, full = TRUE)

##
d.plot = as.data.frame(emmeans(avg_mod, "year",
        at = list(year = sort(unique(birddattest$year))),
        type = "response",
        data = birddattest,
        subset = "wrap:cond"))

ggplot(data = d.plot, aes(x = year, y = response)) +
  geom_ribbon(aes(ymin = response - SE, ymax = response + SE), fill = "grey") +
  geom_point() +
  geom_line()









glo.mod <- glmmTMB(count ~ scale(year) + doy + I(doy^2) + tsm +
                     pressure + wind.speed + wind.dir.cos + wind.dir.sin + obs.hours +
                     (1 | observer) + (scale(year) | species), 
                   data = all.mb, family = nbinom2, na.action = "na.fail")

modlistt <- dredge(glo.mod, rank = "AICc", subset = dc(`cond(doy)`, `cond(I(doy^2))`))

dd2 <- subset(modlistt, !is.na(AICc))

avg_modt <- model.avg(modlistt, fit = T)

summary(avg_modt)


d.plott = as.data.frame(emmeans(avg_modt, "year",
                               at = list(year = sort(unique(all.mb$year))),
                               type = "response",
                               data = all.mb,
                               subset = "wrap:cond"))

ggplot(data = d.plott, aes(x = year, y = response)) +
  geom_ribbon(aes(ymin = response - SE, ymax = response + SE), fill = "grey") +
  geom_point() +
  geom_line()
