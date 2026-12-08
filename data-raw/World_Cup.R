library(tidyverse)
library(rvest)

url <-
  "https://en.wikipedia.org/wiki/FIFA_World_Cup_records_and_statistics"

page <- read_html(url)

tables <- page %>%
  html_nodes("table")

tournaments <- tables %>%
  .[[1]] %>%
  html_table(header = FALSE, fill = TRUE)

goals <- tables %>%
  .[[12]] %>%
  html_table(header = FALSE, fill = TRUE)

attendance <- tables %>%
  .[[17]] %>%
  html_table(header = FALSE, fill = TRUE)

hosts_clean <- tournaments %>%
  select(Year = 1, Hosts = 2) %>%
  mutate(
    Year = str_extract(as.character(Year), "^[0-9]{4}"),
    Year = as.numeric(Year),
    Hosts = str_remove_all(Hosts, "\\[[^]]*\\]"),
    Hosts = str_trim(Hosts)
  ) %>%
  filter(Year <= 2026) %>%
  group_by(Year) %>%
  summarise(Hosts = Hosts[1])

goals_clean <- goals %>%
  select(Year = 1, Goals = 3) %>%
  mutate(
    Year = str_extract(as.character(Year), "^[0-9]{4}"),
    Year = as.numeric(Year),
    Goals = str_extract(as.character(Goals), "^[0-9]+"),
    Goals = as.numeric(Goals)
  ) %>%
  filter(Year <= 2026) %>%
  group_by(Year) %>%
  summarise(Goals = Goals[1])

attendance_clean <- attendance %>%
  select(Year = 1, Matches = 2, Totalattendance = 3) %>%
  mutate(
    Year = str_extract(as.character(Year), "^[0-9]{4}"),
    Year = as.numeric(Year)
  ) %>%
  filter(Year <= 2026) %>%
  mutate(
    Matches = as.numeric(Matches),
    Totalattendance = str_remove_all(Totalattendance, ","),
    Totalattendance = str_extract(Totalattendance, "^[0-9]+"),
    Totalattendance = as.numeric(Totalattendance)
  ) %>%
  group_by(Year) %>%
  summarise(
    Matches = Matches[1],
    Totalattendance = Totalattendance[1]
  )

World_Cup <- hosts_clean %>%
  inner_join(attendance_clean, by = "Year") %>%
  inner_join(goals_clean, by = "Year") %>%
  mutate(
    Averageattendance = Totalattendance / Matches,
    WorldCup = str_c(Year, Hosts),
    WorldCup = str_remove_all(WorldCup, "\\s")
  ) %>%
  select(WorldCup, Matches, Goals, Totalattendance, Averageattendance)

usethis::use_data(World_Cup)
