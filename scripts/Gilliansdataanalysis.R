library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)

## Loading data sets 
flowering <- read.csv("data/pheno_plant_data.csv")
climate <- read.csv("data/climatedataRMBL_1975_2022.csv")

## Calculating average flowering data for each species in each year and filtering for just 1 flower (First Flower).
flowering_avg <- flowering |>
  filter(
    YEAR >= 1975,
    YEAR <= 2012,
    `X..FLOWERS` == 1,
    !stringr::str_detect(PLOT, "GH")
  ) |>
  group_by(YEAR, SPECIES, FLOWER_TIME, PLOT) |>
  summarise(
    flowering_DOY = mean(DOY, na.rm = TRUE),
    n_plants = sum(!is.na(DOY)),
    .groups = "drop"
  )

View(flowering_avg)

## Subsetting climate data to relevant columns for study.
climate_RMBL <- climate |> 
  select(year, snowpack, snowmelt.doy, spring.mean.temp.C.cb, spring.water.mm.bb, spring.snow.density.bb, summer.mean.temp.C.cb, summer.precip.mm.cb, fall.mean.temp.C.cb, fall.precip.mm.cb, summerfall.mean.temp.C.cb, summerfall.precip.mm.cb, winter.mean.temp.C.cb, winter.water.mm.bb, winter.snow.density.bb, winterspring.precip.mm.bb, winterspring.snow.density.bb, no.frost.days, year.phase)

View(climate_RMBL)

## Filtering for chosen study frame (1975-2012).
climate_study <- climate_RMBL |> 
  filter(year>=1975, year<=2012)

View(climate_study)

## Combining data sets.
summary(climate_study)
summary(flowering_avg)

analysis_data <- flowering_avg |> 
  left_join(climate_study, by = c("YEAR" = "year"))

View(analysis_data)

## Data set now working with is called "analysis_data".

## Ensuring categorical grouping variables are factors 
analysis_data <- analysis_data |>
  mutate(
    SPECIES = as.factor(SPECIES),
    PLOT = as.factor(PLOT),
    FLOWER_TIME = as.factor(FLOWER_TIME)
  )

## Scaling continuous climate predictors 
analysis_data <- analysis_data |>
  mutate(
    scaled_snowmelt = scale(snowmelt.doy),
    scaled_spring_temp = scale(spring.mean.temp.C.cb),
    scaled_summer_temp = scale(summer.mean.temp.C.cb),
    scaled_summer_precip = scale(summer.precip.mm.cb)
  )

### Power Test
install.packages("simr")
library(simr)

## Creating model object 
library(lme4)
library(lmerTest)

# Create and save the model object
model_hypotheses <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data
)

# Test power for the fixed effect of scaled_snowmelt across varying numbers of species in dataset
snowmelt_power_curve <- powerCurve(
  model_hypotheses, 
  test = fixed("scaled_snowmelt"), 
  along = "SPECIES"
)

# View the results summary
print(snowmelt_power_curve)

# Plot the power curve to visualize the threshold
plot(snowmelt_power_curve)
