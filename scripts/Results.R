##########################

### Exploring results of models

##########################

## View summary for formal interactions
summary(model_interaction)

## Early-flowering species model information

selection_early
summary(avg_early)
sw(avg_early)

## Late-flowering species model information

selection_late
summary(avg_late)
sw(avg_late)

## Determining sd of variables to unscale and interpret results

summary
sd(analysis_data$snowmelt.doy, na.rm = T)
sd(analysis_data$spring.mean.temp.C.cb, na.rm = T)
sd(analysis_data$summer.precip.mm.cb, na.rm = T)
sd(analysis_data$summer.mean.temp.C.cb, na.rm = T)
