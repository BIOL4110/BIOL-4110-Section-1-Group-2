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









