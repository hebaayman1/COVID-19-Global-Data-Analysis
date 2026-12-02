library(tidyverse)

covid_transformed <- readRDS(
  "data/processed/covid_transformed.rds"
)

covid_transformed %>%
  summarise(
    death_rate_mismatches = sum(
      abs(deaths_per_100_cases -
            (deaths / confirmed * 100)) > 0.01
    ),
    recovery_rate_mismatches = sum(
      abs(recovered_per_100_cases -
            (recovered / confirmed * 100)) > 0.01
    ),
    weekly_change_mismatches = sum(
      weekly_change !=
        confirmed - confirmed_last_week
    ),
    weekly_growth_mismatches = sum(
      abs(weekly_growth_pct -
            (weekly_change / confirmed_last_week * 100)) > 0.01
    )
  )

covid_features <- covid_transformed %>%
  mutate(
    active_case_pct = active / confirmed * 100,
    
    new_cases_share_pct = new_cases / confirmed * 100,
    
    global_confirmed_share_pct =
      confirmed / sum(confirmed) * 100
  )

# Check dataset dimensions
dim(covid_features)

# Preview new features
covid_features %>%
  select(
    country,
    active_case_pct,
    new_cases_share_pct,
    global_confirmed_share_pct
  ) %>%
  head()

covid_features %>%
  select(
    active_case_pct,
    new_cases_share_pct,
    global_confirmed_share_pct
  ) %>%
  summary()

sum(covid_features$global_confirmed_share_pct)

covid_features %>%
  summarise(
    invalid_active_pct = sum(
      active_case_pct < 0 | active_case_pct > 100
    ),
    invalid_new_cases_pct = sum(
      new_cases_share_pct < 0 | new_cases_share_pct > 100
    ),
    invalid_global_share = sum(
      global_confirmed_share_pct < 0 |
        global_confirmed_share_pct > 100
    )
  )


saveRDS(
  covid_features,
  "data/processed/covid_features.rds"
)

write_csv(
  covid_features,
  "data/processed/covid_features.csv"
)
