library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(ggplot2)

## Loading data sets 
flowering <- read.csv("data/phenologydata_1973_2012.csv")
climate <- read.csv("data/climatedataRMBL_1975_2022.csv")

## Calculating average flowering data for each species in each year and filtering for just 1 flower (First Flower).
flowering_avg <- flowering |>
  filter(
    YEAR >= 1975,
    YEAR <= 2012,
    `X..FLOWERS` == 1
  ) |>
  group_by(YEAR, SPECIES, FLOWER_TIME) |>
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

## Checking flowering groups.
table(analysis_data$FLOWER_TIME)

##Check missing data.
colSums(is.na(analysis_data))

## Plotting flowering dates overtime.
library(ggplot2)
ggplot(analysis_data,
       aes(x = YEAR, y = flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE)+
  facet_wrap(~ SPECIES)+
  labs(
    x = "Year",
    y = "Mean flowering day of year",
    colour = "Flowering group"
  )+
  theme_bw()





