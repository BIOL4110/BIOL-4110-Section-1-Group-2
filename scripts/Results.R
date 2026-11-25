##########################

### Exploring results of models

##########################

## View summary for formal interactions
summary(model_interaction)

## Early-flowering species model information

selection_early # identify best fitting models and AICc scores

summary(model_early) # summary of best fitting model, using REML


## Late-flowering species model information

selection_late # identify best fitting models and AICc scores

summary(avg_late) # summary of selected best fitting model, using REML

## Determining sd of variables to interpret results

# Early
sd(early_data$snowmelt.doy, na.rm = T)
sd(early_data$spring.mean.temp.C.cb, na.rm = T)
sd(early_data$summer.precip.mm.cb, na.rm = T)
sd(early_data$summer.mean.temp.C.cb, na.rm = T)

# Late
sd(late_data$snowmelt.doy, na.rm = T)
sd(late_data$spring.mean.temp.C.cb, na.rm = T)
sd(late_data$summer.precip.mm.cb, na.rm = T)
sd(late_data$summer.mean.temp.C.cb, na.rm = T)


