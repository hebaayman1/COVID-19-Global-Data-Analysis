library(tidyverse)

covid_clean <- readRDS(
  "data/processed/covid_clean.rds"
)

covid_transformed <- covid_clean %>%
  rename(
    country = `Country/Region`,
    confirmed = Confirmed,
    deaths = Deaths,
    recovered = Recovered,
    active = Active,
    new_cases = `New cases`,
    new_deaths = `New deaths`,
    new_recovered = `New recovered`,
    deaths_per_100_cases = `Deaths / 100 Cases`,
    recovered_per_100_cases = `Recovered / 100 Cases`,
    deaths_per_100_recovered = `Deaths / 100 Recovered`,
    confirmed_last_week = `Confirmed last week`,
    weekly_change = `1 week change`,
    weekly_growth_pct = `1 week % increase`,
    who_region = `WHO Region`
  )

covid_transformed <- covid_transformed %>%
  mutate(
    who_region = as.factor(who_region)
  )

covid_transformed <- covid_transformed %>%
  relocate(country, who_region)

# Check dimensions
dim(covid_transformed)

# Check column names
names(covid_transformed)

# Check structure and data types
glimpse(covid_transformed)

# Check factor levels
levels(covid_transformed$who_region)

# Check missing values
colSums(is.na(covid_transformed))


saveRDS(
  covid_transformed,
  "data/processed/covid_transformed.rds"
)

write_csv(
  covid_transformed,
  "data/processed/covid_transformed.csv"
)