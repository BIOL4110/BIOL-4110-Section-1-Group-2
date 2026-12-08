##########

# Download raw datasets, clean and filter data to prepare for analysis

##########

library(tidyverse)

## Loading each data set into R.
flowering <- read.csv("data/raw/Phen_plant_data.csv")
climate <- read.csv("data/raw/climatedataRMBL_1975_2022.csv")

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

## Calculating day of first flower for each species, in each plot, in each year.
flowering_avg <- flowering2 |>
  filter(
    YEAR >= 1975,
    YEAR <= 2012,
    !is.na(DOY),
    `X..FLOWERS` > 0,
    !stringr::str_detect(PLOT, "GH")) |>
  group_by(YEAR, SPECIES, FLOWER_GROUP, PLOT) |>
  summarise(
    flowering_DOY = min(DOY, na.rm = TRUE),
    n_censuses = sum(!is.na(DOY)),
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

## Centering year to provide meaningful intercept rather than year 0
analysis_data <- analysis_data |> 
  mutate(YEAR_centered = YEAR - 1975)

## Scaling predictors and getting rid of NAs.
analysis_data <- analysis_data |>
  mutate(SPECIES = as.factor(SPECIES),
         PLOT = as.factor(PLOT),
         FLOWER_GROUP = as.factor(FLOWER_GROUP),
         scaled_snowmelt = as.numeric(scale(snowmelt.doy)),
         scaled_spring_temp = as.numeric(scale(spring.mean.temp.C.cb)),
         scaled_summer_temp = as.numeric(scale(summer.mean.temp.C.cb)),
         scaled_summer_precip = as.numeric(scale(summer.precip.mm.cb))
  )|>
  tidyr::drop_na(flowering_DOY, scaled_snowmelt, scaled_spring_temp, scaled_summer_temp, scaled_summer_precip, SPECIES, PLOT)

## Disclaimer: Year cannot directly compare year to other fixed variables in analysis as it has not been scaled.
