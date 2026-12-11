##########################

### Exploring results of models and creating figures displaying results 

##########################

## View summaries for models

# Formal interactions model information and saving results to tables folder.
summary(model_interaction)
summary(model_late)
interaction_results <- tidy(model_interaction, effects = "fixed", conf.int = TRUE)
write_csv(interaction_results, here("output", "tables", "model_interaction_results.csv"))

# Early-flowering species model information (already saved to tables folder).
summary(model_early) 

# Late-flowering species model information (already saved to tables folder).
summary(model_late)

## Extracting 95% confidence intervals

confint(model_early)
confint(model_late)

## Determining mean and sd of unscaled variables to interpret results and saving results to tables folder.

unscaled_data_summary <- tibble(variable = c(
  "snowmelt.doy",
  "spring.mean.temp.C.cb",
  "summer.precip.mm.cb",
  "summer.mean.temp.C.cb"),
  sd = c(sd(analysis_data$snowmelt.doy, na.rm = T),
         sd(analysis_data$spring.mean.temp.C.cb, na.rm = T),
         sd(analysis_data$summer.precip.mm.cb, na.rm = T),
         sd(analysis_data$summer.mean.temp.C.cb, na.rm = T)),
  mean = c(mean(analysis_data$snowmelt.doy, na.rm = T),
           mean(analysis_data$spring.mean.temp.C.cb, na.rm = T),
           mean(analysis_data$summer.precip.mm.cb, na.rm = T),
           mean(analysis_data$summer.mean.temp.C.cb, na.rm = T)))

write_csv(unscaled_data_summary, here("output", "tables", "unscaled_climate_data_summary.csv"))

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
  gg = TRUE,
  rug = FALSE,
  line = list(col = "blue"),
  fill = list(fill = "blue", alpha = 0.3)
) +
  labs(
    x = "Snowmelt date (day of year)",
    y = "Date of first flowering (day of year)"
  ) +
  theme_classic()

## Modeling spring temperature for early species 
F2E <- visreg(
  model_early_unscaled,
  "spring.mean.temp.C.cb",
  gg = TRUE,
  rug = FALSE,
  line = list(col = "blue"),
  fill = list(fill = "blue", alpha = 0.3)
) +
  labs(
    x = "Mean spring temperature (°C)",
    y = "Date of first flowering (day of year)"
  ) +
  theme_classic()

## Modeling snowmelt for late species 
F3L <- visreg(
  model_late_unscaled,
  "snowmelt.doy",
  gg = TRUE,
  rug = FALSE,
  line = list(col = "red"),
  fill = list(fill = "red", alpha = 0.3)
) +
  labs(
    x = "Snowmelt date (day of year)",
    y = "Date of first flowering (day of year)"
  ) +
  theme_classic()

## Modeling summer temperature for late species 
F4L <- visreg(
  model_late_unscaled,
  "summer.mean.temp.C.cb",
  gg = TRUE,
  rug = FALSE,
  line = list(col = "red"),
  fill = list(fill = "red", alpha = 0.3)
) +
  labs(
    x = "Mean summer temperature (°C)",
    y = "Date of first flowering (day of year)"
  ) +
  theme_classic()

### Viewing the graphs 
F1E
F2E
F3L
F4L

## Combining figures based on flower group 

library(patchwork)

## Creating Figure 1 which combines F1E and F2E

Figure1 <- (F1E + F2E) +
  plot_annotation(tag_levels = "A")

## Creating Figure 2 which combines F3L and F4L

Figure2 <- (F3L + F4L) +
  plot_annotation(tag_levels = "A")

## Saving all figures into output figures folder.

library(ggplot2)
library(here)

## Creating path for figure outputs in our output folder
output_folder <- here::here("output", "figures")

## Saving F1E
ggsave(filename = file.path(output_folder, "F1E_early_snowmelt.png"),
       plot = F1E,
       width = 1700,
       height = 1300,
       units = "px",
       dpi = 300,
)

## Saving F2E
ggsave(filename = file.path(output_folder, "F2E_early_springtemp.png"),
       plot = F2E,
       width = 1700,
       height = 1300,
       units = "px",
       dpi = 300,
)

## Saving F3L
ggsave(filename = file.path(output_folder, "F3L_late_snowmelt.png"),
       plot = F3L,
       width = 1700,
       height = 1300,
       units = "px",
       dpi = 300,
)

## Saving F4L
ggsave(filename = file.path(output_folder, "F4L_late_summertemp.png"),
       plot = F4L,
       width = 1700,
       height = 1300,
       units = "px",
       dpi = 300,
)

## Saving Figure 1
ggsave(filename = file.path(output_folder, "Figure1_early.png"),
       plot = Figure1,
       width = 3400,
       height = 1300,
       units = "px",
       dpi = 300,
)

## Saving Figure 2
ggsave(filename = file.path(output_folder, "Figure2_late.png"),
       plot = Figure2,
       width = 3400,
       height = 1300,
       units = "px",
       dpi = 300,
)
