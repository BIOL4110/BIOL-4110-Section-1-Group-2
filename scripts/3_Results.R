##########################

### Exploring results of models and creating figures

##########################

## View summaries for models

# Formal interactions model information
summary(model_interaction)

# Early-flowering species model information
summary(model_early) 

# Late-flowering species model information
summary(model_late)


## Extracting 95% confidence intervals

confint(model_early)
confint(model_late)

## Determining sd of unscaled variables to interpret results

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

## Overall summary of analysis_data
analysis_data |>
  summarise(
    n_observations = n(),
    n_species = n_distinct(SPECIES),
    n_years = n_distinct(YEAR),
    min_year = min(YEAR, na.rm = TRUE),
    max_year = max(YEAR, na.rm = TRUE),
    total_plants = sum(n_censuses, na.rm = TRUE)
  )



##############

### Creating Figures to represent results using visreg 

##############

library(visreg)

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

