##########
 
# Evaluating and selecting models for statistical analysis

##########

library(tidyverse)
library(MuMIn)
library(lme4)
library(lmerTest)
library(broom.mixed)
library(here)

## All species model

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

## View summary for all species.
summary(model_allspecies)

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

## Comparing AICc values of all species and interaction models and saving results to tables folder.

AICc_comp <- AICc(model_allspecies, model_interaction) |> rownames_to_column(var = "model")

write_csv(AICc_comp, here("output", "tables", "allspecies_vs_interaction_AICc.csv"))

  # interaction model has the lower AICc value, indicating support for separating by flowering group

###########

# MuMIns

###########

### MuMIn analysis to find best model for early and late flowering species

## Set NA handling to get rid of missing data.
options(na.action = "na.fail")

### Preforming MuMIns for early vs. late flowering species 

## Creating datasets for each group of species "early" vs. "late".
early_data <- analysis_data |> filter(FLOWER_GROUP == "early")
late_data <- analysis_data |> filter(FLOWER_GROUP == "late")

### MuMIn for Early 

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

## Run MuMIn model selection to compare all combinations of climactic predictors and save results to table folder. 
selection_early <- dredge(
  ML_early,
  rank = "AICc",
  fixed = "YEAR_centered"
)

write_csv(as.data.frame(selection_early), here("output", "tables", "MuMIn_selection_early.csv"))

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

## Run MuMIn model selection to compare all combinations of climactic predictors and save results to tables folder. 
selection_late <- dredge(
  ML_late,
  rank = "AICc",
  fixed = "YEAR_centered"
)

write_csv(as.data.frame(selection_late), here("output", "tables", "MuMIn_selection_late.csv"))

## View model selection results.
selection_late

## Identifying best supported models. 

## Selecting models within 2 AICc units. 
top_late <- get.models(
  selection_late,
  subset = delta < 2
)

top_late

##########

# Running best supported models

##########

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

# View summaries for each group and saving results of each to the tables folder.
summary(model_early)
early_results <- tidy(model_early, effects = "fixed", conf.int = TRUE)
write_csv(early_results, here("output", "tables", "model_early_results.csv"))

summary(model_late)
late_results <- tidy(model_late, effects = "fixed", conf.int = TRUE)
write_csv(late_results, here("output", "tables", "model_late_results.csv"))
