library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(ggplot2)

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

## Comparing species flow date in each year with the same species flowering date in 1975

library(tidyverse)

species_change <- analysis_data |> 
  group_by(SPECIES) |> 
  mutate(
    baseline = flowering_DOY[YEAR == 1975][1],
    change_DOY = flowering_DOY - baseline
  ) |> 
  ungroup()

## Calculating average change for each group per year.

annual_change <- species_change |> 
  group_by(YEAR, FLOWER_TIME) |> 
  summarise(
    mean_change = mean(change_DOY, na.rm = TRUE), .groups = "drop"
  )

## Plotting average change overtime 

library(ggplot2)
ggplot(annual_change,
       aes(x = YEAR,
           y = mean_change,
           color = FLOWER_TIME)) +
  
  # Horizontal baseline at zero
  geom_hline(yintercept = 0,
             linetype = "dashed",
             color = "grey50",
             inherit.aes = FALSE) +
  
  # Fainter scatterplot points
  geom_point(size = 2.5, alpha = 0.3) +
  
  # Separate linear trendlines
  geom_smooth(
    aes(group = FLOWER_TIME),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 1.2
  ) +
  
  labs(
    x = "Year",
    y = "Average Change in First Flowering Date (days)",
    color = "Flowering Group"
  ) +
  
  scale_color_manual(
    values = c(
      "early" = "blue",
      "late" = "red"
    )
  ) +
  
  theme_classic() +
  
  theme(
    legend.position = "right"
  )

## Data table summerizing sample size for dataset 

library(dplyr)

species_table <- analysis_data %>%
  distinct(SPECIES, FLOWER_TIME) %>%
  arrange(FLOWER_TIME, SPECIES)

print(species_table, n = Inf)

library(dplyr)

sample_size <- analysis_data %>%
  group_by(FLOWER_TIME) %>%
  summarise(
    Sample_size = sum(!is.na(flowering_DOY)),
    Number_of_species = n_distinct(
      SPECIES[!is.na(flowering_DOY)]
    ),
    Number_of_years = n_distinct(
      YEAR[!is.na(flowering_DOY)]
    ),
    .groups = "drop"
  )

print(sample_size)

head(analysis_data)
