library(tidyverse)
library(readr)
covid_data <- read.csv("data/covid_data.csv")

# change date to date time and convert to tibble
covid_data <- covid_data |>
  mutate(
    date = ymd(date)
  ) |>
  as_tibble()

# find and remove aggregate rows aggregate information
covid_data |>
  filter(!is.na(continent), str_detect(code, "^OWID_")) |>
  distinct(country, code, continent)

new_covid_data <- covid_data |>
  filter(!is.na(continent) | !str_detect(code, "^OWID_"))

# various countries collected data using different time markers and
# some countries did not reported data for certain variables so evaluating and
# altering missingenss on a large scale is not wise
