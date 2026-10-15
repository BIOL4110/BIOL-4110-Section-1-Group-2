library(readxl)
Fish <- read_excel("Data/Fish Contaminant Data 2005-2018.xlsx")
View(Fish)  

library(tidyverse)

fish_ontario <- Fish |> 
  filter(LOCATION_NAME == "Lake Ontario 6b - Whitby Harbour") |> 
  filter(PARAMETER_NAME == "PCB; total") |> 
  select(SPECIES_NAME, LENGTH_CM, WEIGHT_GRAM, SEX, PARAMETER_NAME, VALUE)

library(dplyr)
library(stringr)

fish_ontario <- Fish |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  select(SPECIES_NAME, LENGTH_CM, WEIGHT_GRAM, SEX, PARAMETER_NAME, VALUE)

##What is the relation ship between lake trout and pcb [] on body length?
lake_trout <- Fish |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  filter(SPECIES_NAME == "Lake Trout") |> 
  select(SPECIES_NAME, LENGTH_CM, WEIGHT_GRAM, SEX, PARAMETER_NAME, VALUE)

ggplot() + 
  geom_line(data = lake_trout, aes(x = LENGTH_CM, y = VALUE)) + 
  labs(x = "body length", y = "Concentration")



##Plot body length vs conc
ggplot() + 
  geom_line(data = fish_ontario, aes(x = LENGTH_CM, y = VALUE)) + 
  facet_wrap(~ SPECIES_NAME) +
  labs(x = "body length", y = "Concentration")



##Concentration over time
library(lubridate)

conc_time <- Fish |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  filter(SPECIES_NAME == "Lake Trout") |>
  mutate(SAMPLE_DATE = dmy(SAMPLE_DATE)) |>
  select(SPECIES_NAME, LENGTH_CM, WEIGHT_GRAM, SEX,
         PARAMETER_NAME, VALUE, SAMPLE_DATE)

ggplot(conc_time, aes(x = SAMPLE_DATE, y = VALUE)) +
  geom_line() +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = "Year", y = "PCB concentration")


##body length over time

time_body <- Fish |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  filter(SPECIES_NAME == "Lake Trout") |>
  mutate(
    SAMPLE_DATE = dmy(SAMPLE_DATE),
    Year = year(SAMPLE_DATE)
  ) |>
  group_by(Year) |>
  summarise(
    mean_length = mean(LENGTH_CM, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(time_body, aes(x = Year, y = mean_length)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = scales::breaks_width(2)) +
  labs(x = "Year", y = "Mean body length (cm)")

ggplot(time_body, aes(x = SAMPLE_DATE, y = LENGTH_CM)) +
  geom_line() +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = "Year", y = "body length")

ggplot() +
  geom_line(data = time_body, aes(x = Year, y = mean_length)) + 
              labs( x = time,
                    y = length)

##Combined fish data from 1967-2018
##lake trout 2 is with all of the data
library(readxl)
combined_fish <- read_excel("Data/combined_fish.xlsx")
View(combined_fish)

lake_trout2 <- combined_fish |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  filter(SPECIES_NAME == "Lake Trout") |> 
  select(SPECIES_NAME, LENGTH_CM, WEIGHT_GRAM, SEX, PARAMETER_NAME, VALUE)

ggplot() + 
  geom_line(data = lake_trout, aes(x = LENGTH_CM, y = VALUE)) + 
  labs(x = "body length", y = "Concentration")


time_body <- lake_trout2 |>
  filter(str_detect(LOCATION_NAME, "Ontario")) |>
  filter(PARAMETER_NAME == "PCB; total") |>
  filter(SPECIES_NAME == "Lake Trout") |>
  mutate(
    SAMPLE_DATE = dmy(SAMPLE_DATE),
    Year = year(SAMPLE_DATE)) |>
  group_by(Year) |>
  summarise(mean_length = mean(LENGTH_CM, na.rm = TRUE),
    .groups = "drop")

ggplot() +
  geom_line(data = time_body, aes(x = Year, y = mean_length)) + 
  labs( x = time,
        y = length)



