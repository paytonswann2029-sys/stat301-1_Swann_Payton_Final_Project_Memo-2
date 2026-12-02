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
  filter(!is.na(continent), !str_detect(code, "^OWID_"), continent != "")

# various countries collected data using different time markers and
# some countries did not reported data for certain variables so evaluating and
# altering missingenss on a large scale is not wise

# graph of all covid cases

t_cases <- new_covid_data |>
  ggplot(aes(x = date, y = total_cases, group = country)) +
  geom_line(alpha = 0.4) +
  facet_wrap(~continent) +
  labs(
    title = "Total Covid Cases Over Time",
    subtitle = "Growth rate of Covid from 2020 to 2026",
    x = "Year", y = "Case Count"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
tcases

# graph of reproductive rates

r_rate <- new_covid_data |>
  ggplot(aes(x = date, y = reproduction_rate, group = country)) +
  geom_line(alpha = 0.4) +
  facet_wrap(~continent) +
  labs(
    title = "Reproduction Rate Over Time",
    subtitle = "Growth rate of Covid from 2020 to 2026",
    x = "Year", y = "Case Count"
  ) +
  scale_x_date(
    date_breaks = "1 years", date_labels = "%Y",
    limits = as.Date(c("2020-01-01", "2023-01-01"))
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
r_rate


r_rate <- new_covid_data |>
  ggplot(aes(x = date, y = reproduction_rate, group = country)) +
  geom_line(alpha = 0.4) +
  facet_wrap(~continent) +
  labs(
    title = "Reproduction Rate Over Time",
    subtitle = "Change in Reproductive Rates from 2020 to 2026",
    x = "Year", y = "Case Count"
  ) +
  scale_x_date(
    date_breaks = "1 years", date_labels = "%Y",
    limits = as.Date(c("2020-01-01", "2023-01-01"))
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
r_rate

d_prevalence <- new_covid_data |>
  mutate(
    diabetes_group = case_when(
      diabetes_prevalence < 15 ~ "Average",
      diabetes_prevalence < 30 ~ "High",
      diabetes_prevalence >= 30 ~ "Very High"
    ) |> factor(levels = c("Average", "High", "Very High"))
  ) |>
  ggplot(aes(x = diabetes_prevalence)) +
  geom_bar(colour = country)
d_prevalence


repro_data <- new_covid_data |>
  filter(!is.na(reproduction_rate)) |>
  distinct(country, code, continent) |>
  print(n = Inf)

test2 <- new_covid_data |>
  select(country, reproduction_rate)
