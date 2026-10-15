library(dplyr)
library(ggplot2)

# load data

fish1raw <- read.csv("data/Fish Contaminant Data 1999-2001.csv")

fish1 <- fish1raw %>%
  filter(LOCATION_NAME)