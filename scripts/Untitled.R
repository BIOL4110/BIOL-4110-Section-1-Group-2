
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

average_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, snowmelt.doy) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")

ggplot(
  average_flowering,
  aes(x = snowmelt.doy, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Snowmelt date (day of year)",
    y = "Mean first flowering date (day of year)", colour = "Flowering group") +
  theme_bw()


## Spring temp
average_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, spring.mean.temp.C.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")


ggplot(
  average_flowering,
  aes(x = spring.mean.temp.C.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Spring Temperature",
       y = "Mean first flowering date (day of year)", colour = "Flowering group") +
  theme_bw()

##Summer temp
average_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, summer.mean.temp.C.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")

ggplot(
  average_flowering,
  aes(x = summer.mean.temp.C.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Summer Temperature",
       y = "Mean first flowering date (day of year)", colour = "Flowering group") +
  theme_bw()

##Summer precipitation
average_flowering <- analysis_data |>
  group_by(YEAR, FLOWER_TIME, summer.precip.mm.cb) |>
  summarise(
    mean_flowering_DOY = mean(flowering_DOY),
    .groups = "drop")


ggplot(
  average_flowering,
  aes(x = summer.precip.mm.cb, y = mean_flowering_DOY, colour = FLOWER_TIME)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Summer Precipitation",
       y = "Mean first flowering date (day of year)", colour = "Flowering group") +
  theme_bw()













