library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)

## Was able to subset from actual data so that is now reflected in code
flowering <- read.csv("data/Phen_plant_data.csv")
climate <- read.csv("data/climatedataRMBL_1975_2022.csv")

head(flowering)

## Sub setting for our chosen species and adding flower time to its corresponding species 
early_species <- c(
  "Claytonia lanceolata", "Erythronium grandiflorum", "Delphinium nuttallianum", 
  "Mertensia fusiformis", "Hydrophyllum fendleri", "Mahonia repens", 
  "Ranunculus inamoenus", "Salix monticola", "Fragaria virginiana", "Noccaea montana"
)

late_species <- c(
  "Castilleja linariifolia", "Chamerion angustifolium", "Gentianopsis thermalis", 
  "Aconitum columbianum", "Heterotheca villosa", "Ipomopsis aggregata", 
  "Artemisia tridentata", "Campanula rotundifolia", "Solidago multiradiata", "Anticlea elegans"
)

flowering2 <- flowering |>
  filter(SPECIES %in% c(early_species, late_species)) |>
  mutate(
    FLOWER_TIME = case_when(
      SPECIES %in% early_species ~ "early",
      SPECIES %in% late_species ~ "late"
    )
  )

## Calculating average flowering data for each species in each year and filtering for just 1 flower (First Flower).
flowering_avg <- flowering2 |>
  filter(
    YEAR >= 1975,
    YEAR <= 2012,
    `X..FLOWERS` == 1,
    !stringr::str_detect(PLOT, "GH"), SPECIES %in% c(early_species, late_species)
  ) |>
  mutate(
    FLOWER_TIME = case_when(
      SPECIES %in% early_species ~ "early",
      SPECIES %in% late_species ~ "late"
    )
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

## Scaling predictors and getting rid of NAs
analysis_data <- analysis_data |>
  mutate(SPECIES = as.factor(SPECIES),
         PLOT = as.factor(PLOT),
         FLOWER_TIME = as.factor(FLOWER_TIME),
         scaled_snowmelt = scale(snowmelt.doy),
         scaled_spring_temp = scale(spring.mean.temp.C.cb),
         scaled_summer_temp = scale(summer.mean.temp.C.cb),
         scaled_summer_precip = scale(summer.precip.mm.cb)
  )|>
  tidyr::drop_na(flowering_DOY, scaled_snowmelt, scaled_spring_temp, 
                 scaled_summer_temp, scaled_summer_precip, SPECIES, PLOT)

## Disclaimer: Year cannot be directly compared to other fixed variables as it has not been scaled

## Testing overall climate drivers across the whole area together (not seperating)
model_allspecies <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data,
)

summary(model_allspecies)

## Running models for which climate predictors drive each group of species "early" vs. "late"

early_data <- analysis_data |> filter(FLOWER_TIME == "early")
late_data <- analysis_data |> filter(FLOWER_TIME == "late")

model_early <- lmer(
  flowering_DOY ~ scaled_snowmelt + scaled_spring_temp + 
    scaled_summer_temp + scaled_summer_precip + 
    YEAR +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = early_data
)

model_late <- lmer(
  flowering_DOY ~ scaled_snowmelt + scaled_spring_temp + 
    scaled_summer_temp + scaled_summer_precip + 
    YEAR +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = late_data
)

# View summaries for each group
summary(model_early)
summary(model_late)

## Testing for formal interaction

model_interaction <- lmer(
  flowering_DOY ~ scaled_snowmelt * FLOWER_TIME + 
    scaled_spring_temp * FLOWER_TIME + 
    scaled_summer_temp * FLOWER_TIME + 
    scaled_summer_precip * FLOWER_TIME + 
    YEAR * FLOWER_TIME +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data,
)

summary(model_interaction)