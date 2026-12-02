# Check missing values in each column
colSums(is.na(covid_raw))

# Total missing values
sum(is.na(covid_raw))

# Check duplicate rows
sum(duplicated(covid_raw))

# Check duplicate countries
covid_raw %>%
  count(`Country/Region`) %>%
  filter(n > 1)

covid_raw %>%
  mutate(
    ratio_numeric = suppressWarnings(
      as.numeric(`Deaths / 100 Recovered`)
    )
  ) %>%
  filter(
    !is.finite(ratio_numeric) |
      Recovered == 0
  ) %>%
  select(
    `Country/Region`,
    Deaths,
    Recovered,
    `Deaths / 100 Recovered`,
    ratio_numeric
  )

covid_raw %>%
  filter(
    `1 week change` < 0 |
      `1 week % increase` < 0
  ) %>%
  select(
    `Country/Region`,
    Confirmed,
    `Confirmed last week`,
    `1 week change`,
    `1 week % increase`
  )

covid_raw %>%
  filter(Confirmed != Deaths + Recovered + Active) %>%
  select(
    `Country/Region`,
    Confirmed,
    Deaths,
    Recovered,
    Active
  )

covid_clean <- covid_raw
covid_clean <- covid_clean %>%
  mutate(
    `Deaths / 100 Recovered` = if_else(
      Recovered > 0,
      (Deaths / Recovered) * 100,
      NA_real_
    )
  )

covid_clean <- covid_clean %>%
  mutate(
    zero_recovered_flag = Recovered == 0,
    negative_growth_flag = `1 week change` < 0
  )

# Check dataset dimensions
dim(covid_clean)

# Check data types
glimpse(covid_clean)

# Check missing values
colSums(is.na(covid_clean))

# Check infinite values
sum(is.infinite(covid_clean$`Deaths / 100 Recovered`))

# Check flagged records
sum(covid_clean$zero_recovered_flag)

sum(covid_clean$negative_growth_flag)

# Save cleaned dataset
saveRDS(
  covid_clean,
  "data/processed/covid_clean.rds"
)

write_csv(
  covid_clean,
  "data/processed/covid_clean.csv"
)