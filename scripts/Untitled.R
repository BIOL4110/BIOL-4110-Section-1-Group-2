library(tidyverse)
library(lubridate)
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)


analysis_data <- flowering_avg |> 
  left_join(climate_study, by = c("YEAR" = "year"))



ggplot(analysis_data,
       aes(x = snowmelt.doy, y = flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE)+
  facet_wrap(~ SPECIES)+
  labs(
    x = "flowering date",
    y = "snow melt date",
    colour = "Flowering group"
  )+
  theme_bw()


snowmelt_flowering <- analysis_data |> 
  filter(SPECIES == c("Mahonia repens", "Gentianopsis thermalis"))
  

ggplot(snowmelt_flowering,
       aes(x = snowmelt.doy, y = flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE)+
  labs(
    x = "Snow Melt Date",
    y = "Flowering Date",
    colour = "Flowering group"
  )+
  theme_bw()



summer_flowering <- analysis_data |> 
  filter(SPECIES == c("Mahonia repens", "Gentianopsis thermalis"))


ggplot(summer_flowering,
       aes(x = summer.mean.temp.C.cb, y = flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE)+
  labs(
    x = "Summer Temp",
    y = "Flowering Date",
    colour = "Flowering group"
  )+
  theme_bw()

ggplot(analysis_data,
       aes(x = summer.mean.temp.C.cb, y = flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE)+
  facet_wrap(~ SPECIES)+
  labs(
    x = "flowering date",
    y = "summer temp",
    colour = "Flowering group"
  )+
  theme_bw()


##So across summer temp, they all seem to be negatively correlated with flowering date, meaning that the warmer it gets, the later in the season they flower.

##This is opposite of what we see when looking at snow-melt date with flowering date, where it is positively correlated with both early and late season flowering group. This means that most plants start to flower later in the season.

##Average flowering date across species
viridis_colours <- viridisLite::viridis(10)

##Snow melt date
snow_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, snowmelt.doy) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")

snowmelt_plot <- ggplot(
  snow_flowering,
  aes(x = snowmelt.doy, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, level = 0.95,
    fill = "grey", alpha = 0.25, linewidth = 1, key_glyph = "path") +
  geom_point(aes(shape = FLOWER_TIME), alpha = 0.8, size = 2) +
  scale_shape_manual(
    values = c(early = "circle", late = "triangle"),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  scale_colour_manual(
    values = c(early = viridis_colours[3], late = viridis_colours[7]),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  labs(
    x = "Snowmelt date (day of year)",
    y = "Mean first flowering date (day of year)",
    colour = "Flowering group",
    shape = "Flowering group") +
  theme_bw() +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey", linewidth = 0.3))

##Figure 1. Annual mean first flowering dates in relation to snowmelt date for early- and late-flowering species at the Rocky Mountain Biological Laboratory (RMBL) during the 1975–2012 study period. Snowmelt and flowering dates are expressed as day of year. Each circle represents one annual mean for early-flowering species (n = 37 years), and each triangle represents one annual mean for late-flowering species (n = 37 years). Annual means were calculated across the available species–plot means within each group. Lines show separate linear regressions for the two groups, and shaded bands show pointwise 95% confidence intervals for the fitted mean flowering dates.

##Saving the plots
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

ggsave(filename = "output/figures/snowmelt_plot.png",
  plot = snowmelt_plot,
  width = 8, height = 5.5, units = "in", dpi = 600, bg = "white")


## Spring temp
spring_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, spring.mean.temp.C.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")


spring_temp_plot <- ggplot(
  spring_flowering,
  aes(x = spring.mean.temp.C.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, level = 0.95,
              fill = "grey", alpha = 0.25, linewidth = 1, key_glyph = "path") +
  geom_point(aes(shape = FLOWER_TIME), alpha = 0.8, size = 2) +
  scale_shape_manual(
    values = c(early = "circle", late = "triangle"),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  scale_colour_manual(
    values = c(early = viridis_colours[3], late = viridis_colours[7]),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  labs(
    x = "Spring Temperature (°C)",
    y = "Mean first flowering date (day of year)",
    colour = "Flowering group",
    shape = "Flowering group") +
  theme_bw() +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey", linewidth = 0.3))
##Figure 2. Annual mean first flowering dates in relation to Spring temperature (°C) for early- and late-flowering species at the Rocky Mountain Biological Laboratory (RMBL) during the 1975–2012 study period. Flowering dates are expressed as day of year. Each circle represents one annual mean for early-flowering species (n = 37 years), and each triangle represents one annual mean for late-flowering species (n = 37 years). Annual means were calculated across the available species–plot means within each group. Lines show separate linear regressions for the two groups, and shaded bands show pointwise 95% confidence intervals for the fitted mean flowering dates.

ggsave(filename = "output/figures/spring_temp_plot.png",
       plot = spring_temp_plot,
       width = 8, height = 5.5, units = "in", dpi = 600, bg = "white")

##Summer temp
summer_temp_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, summer.mean.temp.C.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")

summer_temp_plot <- ggplot(
  summer_temp_flowering,
  aes(x = summer.mean.temp.C.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, level = 0.95,
              fill = "grey", alpha = 0.25, linewidth = 1, key_glyph = "path") +
  geom_point(aes(shape = FLOWER_TIME), alpha = 0.8, size = 2) +
  scale_shape_manual(
    values = c(early = "circle", late = "triangle"),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  scale_colour_manual(
    values = c(early = viridis_colours[3], late = viridis_colours[7]),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  labs(
    x = "Summer Temperature (°C)",
    y = "Mean first flowering date (day of year)",
    colour = "Flowering group",
    shape = "Flowering group") +
  theme_bw() +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey", linewidth = 0.3))
##Figure 3. Annual mean first flowering dates in relation to Summer temperature (°C) for early- and late-flowering species at the Rocky Mountain Biological Laboratory (RMBL) during the 1975–2012 study period. Flowering dates are expressed as day of year. Each circle represents one annual mean for early-flowering species (n = 37 years), and each triangle represents one annual mean for late-flowering species (n = 37 years). Annual means were calculated across the available species–plot means within each group. Lines show separate linear regressions for the two groups, and shaded bands show pointwise 95% confidence intervals for the fitted mean flowering dates.

ggsave(filename = "output/figures/summer_temp_plot.png",
       plot = summer_temp_plot,
       width = 8, height = 5.5, units = "in", dpi = 600, bg = "white")


##Summer precipitation
summer_precip_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, summer.precip.mm.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")


summer_precip_plot <- ggplot(
  summer_precip_flowering,
  aes(x = summer.precip.mm.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, level = 0.95,
              fill = "grey", alpha = 0.25, linewidth = 1, key_glyph = "path") +
  geom_point(aes(shape = FLOWER_TIME), alpha = 0.8, size = 2) +
  scale_shape_manual(
    values = c(early = "circle", late = "triangle"),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  scale_colour_manual(
    values = c(early = viridis_colours[3], late = viridis_colours[7]),
    breaks = c("early", "late"),
    labels = c("Early", "Late")) +
  labs(
    x = "Summer Precipitation (mm)",
    y = "Mean first flowering date (day of year)",
    colour = "Flowering group",
    shape = "Flowering group") +
  theme_bw() +
  theme(legend.position = "top", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey", linewidth = 0.3))

##Figure 4. Annual mean first flowering dates in relation to Summer precipitation (mm) for early- and late-flowering species at the Rocky Mountain Biological Laboratory (RMBL) during the 1975–2012 study period. Flowering dates are expressed as day of year. Each circle represents one annual mean for early-flowering species (n = 37 years), and each triangle represents one annual mean for late-flowering species (n = 37 years). Annual means were calculated across the available species–plot means within each group. Lines show separate linear regressions for the two groups, and shaded bands show pointwise 95% confidence intervals for the fitted mean flowering dates.

ggsave(filename = "output/figures/summer_precip_plot.png",
       plot = summer_precip_plot,
       width = 8, height = 5.5, units = "in", dpi = 600, bg = "white")









