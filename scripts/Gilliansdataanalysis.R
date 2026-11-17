library(tidyverse)
library(lme4)
library(lmerTest)

## Loading each data set into R.
flowering <- read.csv("data/Phen_plant_data.csv")
climate <- read.csv("data/climatedataRMBL_1975_2022.csv")

head(flowering)

### Flowering Phenology
## Sub setting for our chosen species and adding flowering time group to its corresponding species. 
early_species <- c(
  "Claytonia lanceolata", "Erythronium grandiflorum", "Delphinium nuttallianum",
  "Mertensia fusiformis", "Hydrophyllum fendleri", "Mahonia repens", 
  "Ranunculus inamoenus", "Salix monticola", "Fragaria virginiana", "Noccaea montana"
)

late_species <- c(
  "Castilleja linariifolia", "Chamerion angustifolium", "Gentianopsis thermalis", "Aconitum columbianum", "Heterotheca villosa", "Ipomopsis aggregata", 
  "Artemisia tridentata", "Campanula rotundifolia", "Solidago multiradiata", "Anticlea elegans"
)

flowering2 <- flowering |>
  filter(SPECIES %in% c(early_species, late_species)) |>
  mutate(
    FLOWER_GROUP = case_when(
      SPECIES %in% early_species ~ "early",
      SPECIES %in% late_species ~ "late"
    )
  )

## Calculating average flowering data for each species in each year and filtering for just 1 flower (first flower).
flowering_avg <- flowering2 |>
  filter(
    YEAR >= 1975,
    YEAR <= 2012,
    `X..FLOWERS` == 1,
    !stringr::str_detect(PLOT, "GH")) |>
  group_by(YEAR, SPECIES, FLOWER_GROUP, PLOT) |>
  summarise(
    flowering_DOY = mean(DOY, na.rm = TRUE),
    n_plants = sum(!is.na(DOY)),
    .groups = "drop"
  )

View(flowering_avg)

### Climate
## Sub setting climate data to relevant columns for study.
climate_RMBL <- climate |> 
  select(year, snowmelt.doy, spring.mean.temp.C.cb, summer.mean.temp.C.cb, summer.precip.mm.cb)

View(climate_RMBL)

## Filtering for chosen study frame (1975-2012).
climate_study <- climate_RMBL |> 
  filter(year>=1975, year<=2012)

View(climate_study)

### Creating Data Set For Our Study
## Combining data sets.
summary(climate_study)
summary(flowering_avg)

analysis_data <- left_join(flowering_avg, climate_study, by = c("YEAR" = "year"))

View(analysis_data)

## Data set now working with is called "analysis_data".

### Statistical Analysis
## Scaling predictors and getting rid of NAs.
analysis_data <- analysis_data |>
  mutate(SPECIES = as.factor(SPECIES),
         PLOT = as.factor(PLOT),
         FLOWER_GROUP = as.factor(FLOWER_GROUP),
         scaled_snowmelt = scale(snowmelt.doy),
         scaled_spring_temp = scale(spring.mean.temp.C.cb),
         scaled_summer_temp = scale(summer.mean.temp.C.cb),
         scaled_summer_precip = scale(summer.precip.mm.cb)
  )|>
  tidyr::drop_na(flowering_DOY, scaled_snowmelt, scaled_spring_temp, scaled_summer_temp, scaled_summer_precip, SPECIES, PLOT)

## Disclaimer: Year cannot directly compare year to other fixed variables in analysis as it has not been scaled.

## Testing overall climate drivers across all species together (not separating).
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

## Running models each group of species "early" vs. "late".
early_data <- analysis_data |> filter(FLOWER_GROUP == "early")
late_data <- analysis_data |> filter(FLOWER_GROUP == "late")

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

# View summaries for each group.
summary(model_early)
summary(model_late)

## Testing for formal interaction.
model_interaction <- lmer(
  flowering_DOY ~ scaled_snowmelt * FLOWER_GROUP + 
    scaled_spring_temp * FLOWER_GROUP + 
    scaled_summer_temp * FLOWER_GROUP + 
    scaled_summer_precip * FLOWER_GROUP + 
    YEAR * FLOWER_GROUP +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data,
)

## View summary for formal interactions.
summary(model_interaction)


## "mumin" package for evaluating suppor tis model ratained 
# model comparison 
# munin to identify top 
# p-values support mumin 