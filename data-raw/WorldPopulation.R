library(tidyverse)
library(readxl)

WorldPopulation <- read_excel(
  "data-raw/World_Population.xlsx",
  sheet = "ESTIMATES",
  skip = 16
) %>%
  filter(Type == "Country/Area") %>%
  select(
    Country = `Region, subregion, country or area *`,
    matches("^(19[5-9][0-9]|20[01][0-9]|2020)$")
  ) %>%
  pivot_longer(
    cols = -Country,
    names_to = "Year",
    values_to = "Population"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    Population = as.numeric(Population)
  )

usethis::use_data(WorldPopulation)
