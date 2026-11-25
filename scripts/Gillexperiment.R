library(tidyverse)
library(lme4)
library(lmerTest)
library(MuMIn)
library(visreg)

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

## Centering year to remove colinearity without changing the slopes. This keeps slopes when analyzing in days/year
analysis_data <- analysis_data |> 
  mutate(YEAR_centered = YEAR - 1975)

### Statistical Analysis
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

## Testing overall climate drivers across all species together (not separating).
model_allspecies <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR_centered +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data
)

summary(model_allspecies)

## Running models each group of species "early" vs. "late".
early_data <- analysis_data |> filter(FLOWER_GROUP == "early")
late_data <- analysis_data |> filter(FLOWER_GROUP == "late")

model_early <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR_centered +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = early_data
)

model_late <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR_centered +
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
    YEAR_centered * FLOWER_GROUP +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = analysis_data
)

## View summary for formal interactions.
summary(model_interaction)

### MuMIns

## Set NA handling to get rid of missing data.
options(na.action = "na.fail")

### Preforming MuMIns for early vs. late flowering species 

## Maximum likelihood early.
ML_early <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR_centered +
    (1|SPECIES) +
    (1|PLOT),
  data = early_data,
  REML = FALSE
)

## Run MuMIn model selection to compare all combinations of climactic predictors. 
selection_early <- dredge(
  ML_early,
  rank = "AICc",
  fixed = "YEAR_centered"
)

## View model selection results.
selection_early

## Identifying best supported models. 

## Selecting models within 2 AICc units. 
top_early <- get.models(
  selection_early,
  subset = delta < 2
)

## Averaging the selected models.
best_early <- first(top_early)

## Viewing the results and calculating the relative variable importance.
summary(best_early)
sw(selection_early)

### MuMIn for Late 

## Maximum likelihood late.
ML_late <- lmer(
  flowering_DOY ~ scaled_snowmelt + 
    scaled_spring_temp + 
    scaled_summer_temp + 
    scaled_summer_precip + 
    YEAR_centered +
    (1|SPECIES) +
    (1|PLOT),
  data = late_data,
  REML = FALSE
)

## Run MuMIn model selection to compare all combinations of climactic predictors. 
selection_late <- dredge(
  ML_late,
  rank = "AICc",
  fixed = "YEAR_centered"
)

## View model selection results.
selection_late

## Identifying best supported models. 

## Selecting models within 2 AICc units. 
top_late <- get.models(
  selection_late,
  subset = delta < 2
)

## Averaging the selected models.
avg_late <- model.avg(
  top_late,
  revised.var = TRUE
)

## Viewing the results and calculating the relative variable importance.
summary(avg_late)
sw(avg_late)

## Checking to make sure summer temp was included as it was never retained in any model.
formula(ML_late)

### Extracting 95% confidence intervals
confint(best_early)
confint(avg_late)

### Creating Figures to represent results using visreg 

## Creating unscaled LMMs for the purpose of the figure axis
model_early_unscaled <- lmer(
  flowering_DOY ~ snowmelt.doy + 
    spring.mean.temp.C.cb + 
    summer.mean.temp.C.cb + 
    summer.precip.mm.cb + 
    YEAR_centered +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = early_data
)

model_late_unscaled <- lmer(
  flowering_DOY ~ snowmelt.doy + 
    spring.mean.temp.C.cb + 
    summer.mean.temp.C.cb + 
    summer.precip.mm.cb + 
    YEAR_centered +
    (1 | SPECIES) + 
    (1 | PLOT),
  data = late_data
)

## Modeling Snowmelt for early species 
F1E <- visreg(
    model_early_unscaled,
    "snowmelt.doy",
    overlay = TRUE,
    partial = FALSE,
    rug = FALSE,
    gg = TRUE,
    line = list(color = "blue"),
    fill = list(fill = scales::alpha("blue", 0.3))
  ) +
    labs(
      x = "Snowmelt date (day of year)",
      y = "Day of first flowering (day of year)"
    ) +
    theme_classic()

## Modeling spring temperature for early species 
F2E <- visreg(
  model_early_unscaled,
  "spring.mean.temp.C.cb",
  overlay = TRUE,
  partial = FALSE,
  rug = FALSE,
  gg = TRUE,
  line = list(color = "blue"),
  fill = list(fill = scales::alpha("blue", 0.3))
) +
  labs(
    x = "Mean spring temperature (°C)",
    y = "Day of first flowering (day of year)"
  ) +
  theme_classic()

## Modeling snowmelt for late species 
F3L <- visreg(
  model_late_unscaled,
  "snowmelt.doy",
  overlay = TRUE,
  partial = FALSE,
  rug = FALSE,
  gg = TRUE,
  line = list(color = "red"),
  fill = list(fill = scales::alpha("red", 0.3))
) +
  labs(
    x = "Snowmelt date (day of year)",
    y = "Day of first flowering (day of year)"
  ) +
  theme_classic()

## Modeling summer temperature for late species 
F4L <- visreg(
  model_late_unscaled,
  "summer.mean.temp.C.cb",
  overlay = TRUE,
  partial = FALSE,
  rug = FALSE,
  gg = TRUE,
  line = list(color = "red"),
  fill = list(fill = scales::alpha("red", 0.3))
) +
  labs(
    x = "Mean summer temperature (°C)",
    y = "Day of first flowering (day of year)"
  ) +
  theme_classic()

### Viewing the graphs 
F1E
F2E
F3L
F4L

# Overall summary of analysis_data
analysis_data |>
  summarise(
    n_observations = n(),
    n_species = n_distinct(SPECIES),
    n_years = n_distinct(YEAR),
    min_year = min(YEAR, na.rm = TRUE),
    max_year = max(YEAR, na.rm = TRUE),
    total_plants = sum(n_censuses, na.rm = TRUE)
  )
