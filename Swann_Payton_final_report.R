library(tidyverse)
library(readr)
library(knitr)
library(dplyr)
library(sf)
library(rnaturalearth)
covid_data <- read.csv("data/covid_data.csv")

# change date to date time and convert to tibble
covid_data <- covid_data |>
  mutate(
    date = ymd(date)
  ) |>
  as_tibble()


covid_rrate <- covid_data |>
  mutate(
    new_cases = lag(new_cases, n = 2)
  ) |>
  ggplot(aes(x = date, group = country)) +
  geom_line(aes(y = new_cases, color = "New Cases"), linewidth = .1, alpha = .4) +
  geom_line(aes(y = reproduction_rate * 1000000, color = "Reproduction Rate"), linewidth = .1, alpha = .4) +
  facet_wrap(~continent) +
  scale_x_date(
    date_breaks = "1 years", date_labels = "%Y",
    limits = as.Date(c("2020-01-01", "2023-01-01"))
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(name = "New Cases", sec.axis = sec_axis(
    ~ . / 1000000,
    name = "Reproduction Rate"
  ), labels = scales::label_number(
    scale_cut = scales::cut_short_scale()
  ), limits = c(0, 2000000))
covid_rrate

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
t_cases


# graph of reproductive rates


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

gdp_table <- new_covid_data |>
  distinct(country, continent, gdp_per_capita) |> # one row per country
  drop_na(gdp_per_capita) |>
  mutate(
    gdp_group = case_when(
      gdp_per_capita < 30000 ~ "Low",
      gdp_per_capita < 75000 ~ "Average",
      gdp_per_capita >= 75000 ~ "Above Average"
    ) |> factor(levels = c("Low", "Average", "Above Average"))
  ) |>
  count(continent, gdp_group) |>
  pivot_wider(names_from = gdp_group, values_from = n, values_fill = 0)

gdp_table

d_prevalence <- new_covid_data |>
  mutate(
    diabetes_group = case_when(
      diabetes_prevalence < 15 ~ "Average",
      diabetes_prevalence < 30 ~ "High",
      diabetes_prevalence >= 30 ~ "Very High"
    ) |> factor(levels = c("Average", "High", "Very High"))
  ) |>
  ggplot(aes(x = diabetes_group, y = reproduction_rate)) +
  geom_boxplot()
d_prevalence

# extreme_poverty: the percent of the countries populatoin that is considered to be in poverity
d_poverty <- new_covid_data |>
  mutate(
    extreme_poverty_group = case_when(
      extreme_poverty < 20 ~ "Low",
      extreme_poverty < 50 ~ "Moderate",
      extreme_poverty >= 50 ~ "High"
    ) |> factor(levels = c("Low", "Moderate", "High"))
  ) |>
  ggplot(aes(x = extreme_poverty_group, y = reproduction_rate)) +
  geom_boxplot()
d_poverty

pov <- new_covid_data |>
  ggplot(aes(x = date, y = extreme_poverty, group = country)) +
  geom_line(alpha = 0.4) +
  facet_wrap(~continent)
pov

# Countries with the least missingness
country_stats <- new_covid_data |>
  group_by(country) |>
  summarize(
    total_rows = n(),
    total_na = sum(is.na(reproduction_rate)),
    actual_rates = sum(!is.na(reproduction_rate))
  ) |>
  arrange(desc(actual_rates)) |>
  head(3)
country_stats

country_stats |>
  left_join(new_covid_data, by = "country") |>
  group_by(country) |>
  mutate(
    new_cases = lag(new_cases, n = 2)
  ) |>
  ggplot(aes(x = date, group = country)) +
  geom_line(aes(y = new_cases, color = "New Cases"),
    linewidth = .1, alpha = 1
  ) +
  geom_line(
    aes(
      y = reproduction_rate * 1000000,
      color = "Reproduction Rate"
    ),
    linewidth = .1, alpha = 1
  ) +
  facet_wrap(~country) +
  scale_x_date(
    date_breaks = "1 years",
    date_labels = "%Y",
    limits = as.Date(c("2020-01-01", "2023-01-01"))
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_y_continuous(
    name = "New Cases",
    sec.axis = sec_axis(
      ~ . / 1000000,
      name = "Reproduction Rate"
    ),
    labels = scales::label_number(
      scale_cut = scales::cut_short_scale()
    ),
    limits = c(0, 2000000)
  )
country_stats

scale_x_date(
  date_breaks = "1 years", date_labels = "%Y",
  limits = as.Date(c("2020-01-01", "2023-01-01"))
) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) |>
  kable(caption = "Countries with the most NA values")
least_miss

# map based on available rr values
world <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

countries_maps <- new_covid_data |>
  group_by(country) |>
  summarise(
    total_observations = sum(!is.na(reproduction_rate))
  )

countries_maps <- countries_maps |>
  mutate(
    country = recode(
      country,
      "United States" = "United States of America"
    )
  )

world_data <- world |>
  left_join(countries_maps, by = c("name" = "country"))

ggplot(world_data) +
  geom_sf(aes(fill = total_observations), color = "white") +
  scale_fill_viridis_c(
    name = "Number of Observations",
    na.value = "gray90"
  ) +
  labs(
    title = "Number of COVID-19 Reproduction Rate Observations by Country"
  ) +
  theme_minimal()

gdp_table <- new_covid_data |>
  distinct(country, continent, gdp_per_capita) |> # one row per country
  drop_na(gdp_per_capita) |>
  mutate(
    gdp_group = case_when(
      gdp_per_capita < 30000 ~ "Low",
      gdp_per_capita < 75000 ~ "Average",
      gdp_per_capita >= 75000 ~ "Above Average"
    ) |> factor(levels = c("Low", "Average", "Above Average"))
  )

colnames(gdp_table)
gdp_table |>
  select(country, gdp_group) |>
  head()

country_stats <- country_stats |>
  left_join(
    gdp_table |> select(country, gdp_group),
    by = "country"
  )
colnames(country_stats)

country_stats <- country_stats |>
  left_join(
    gdp_table |> select(country, gdp_group),
    by = "country"
  )
country_stats |>
  kable(
    caption = "Countries with the Most Data on Reproduction Rates",
    col.names = c(
      "Country",
      "Total Rows",
      "Missing Reproduction Rates",
      "Rows with Reproduction Information",
      "GDP Category"
    )
  )
