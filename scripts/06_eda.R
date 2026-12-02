library(tidyverse)

covid <- readRDS(
  "data/processed/covid_features.rds"
)

global_summary <- covid %>%
  summarise(
    total_countries = n_distinct(country),
    total_regions = n_distinct(who_region),
    total_confirmed = sum(confirmed),
    total_deaths = sum(deaths),
    total_recovered = sum(recovered),
    total_active = sum(active),
    total_new_cases = sum(new_cases),
    total_new_deaths = sum(new_deaths),
    total_new_recovered = sum(new_recovered)
  )

View(global_summary)

# calculate global rate summary 
global_summary <- global_summary %>%
  mutate(
    global_death_rate =
      total_deaths / total_confirmed * 100,
    
    global_recovery_rate =
      total_recovered / total_confirmed * 100,
    
    global_active_rate =
      total_active / total_confirmed * 100
  )

View(global_summary)

write_csv(
  global_summary,
  "results/global_summary.csv"
)

top_confirmed <- covid %>%
  select(
    country,
    who_region,
    confirmed,
    deaths,
    recovered,
    active,
    global_confirmed_share_pct
  ) %>%
  arrange(desc(confirmed)) %>%
  slice_head(n = 10)

View(top_confirmed)

top_confirmed %>%
  summarise(
    total_confirmed = sum(confirmed),
    global_share_pct = sum(
      global_confirmed_share_pct
    )
  )


top_confirmed_plot <- ggplot(
  top_confirmed,
  aes(
    x = reorder(country, confirmed),
    y = confirmed
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Top 10 Countries by Confirmed Cases",
    subtitle = "Historical COVID-19 Dataset",
    x = "Country",
    y = "Confirmed Cases"
  ) +
  theme_minimal()

print(top_confirmed_plot)

ggsave(
  filename = "visualizations/top_10_confirmed.png",
  plot = top_confirmed_plot,
  width = 10,
  height = 6,
  dpi = 300
)

write_csv(
  top_confirmed,
  "results/top_10_confirmed.csv"
)

confirmed_distribution <- covid %>%
  summarise(
    minimum = min(confirmed),
    q1 = quantile(confirmed, 0.25),
    median = median(confirmed),
    mean = mean(confirmed),
    q3 = quantile(confirmed, 0.75),
    maximum = max(confirmed),
    standard_deviation = sd(confirmed),
    iqr = IQR(confirmed)
  )

View(confirmed_distribution)

confirmed_histogram <- ggplot(
  covid,
  aes(x = confirmed)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Distribution of Confirmed Cases",
    x = "Confirmed Cases",
    y = "Number of Countries"
  ) +
  theme_minimal()

print(confirmed_histogram)


confirmed_log_histogram <- ggplot(
  covid,
  aes(x = confirmed)
) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_log10(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Distribution of Confirmed Cases",
    subtitle = "Logarithmic Scale",
    x = "Confirmed Cases (Log Scale)",
    y = "Number of Countries"
  ) +
  theme_minimal()

print(confirmed_log_histogram)

q1 <- quantile(covid$confirmed, 0.25)
q3 <- quantile(covid$confirmed, 0.75)

iqr_value <- IQR(covid$confirmed)

lower_bound <- q1 - 1.5 * iqr_value
upper_bound <- q3 + 1.5 * iqr_value

lower_bound
upper_bound


confirmed_outliers <- covid %>%
  filter(
    confirmed < lower_bound |
      confirmed > upper_bound
  ) %>%
  select(
    country,
    who_region,
    confirmed,
    global_confirmed_share_pct
  ) %>%
  arrange(desc(confirmed))

View(confirmed_outliers)

nrow(confirmed_outliers)


ggsave(
  "visualizations/confirmed_distribution.png",
  plot = confirmed_histogram,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/confirmed_log_distribution.png",
  plot = confirmed_log_histogram,
  width = 10,
  height = 6,
  dpi = 300
)

write_csv(
  confirmed_distribution,
  "results/confirmed_distribution.csv"
)

write_csv(
  confirmed_outliers,
  "results/confirmed_outliers.csv"
)


top_deaths <- covid %>%
  select(
    country,
    who_region,
    confirmed,
    deaths
  ) %>%
  arrange(desc(deaths)) %>%
  slice_head(n = 10)

View(top_deaths)


mortality_analysis <- covid %>%
  mutate(
    cfr = deaths / confirmed * 100
  ) %>%
  select(
    country,
    who_region,
    confirmed,
    deaths,
    cfr
  )

top_cfr_all <- mortality_analysis %>%
  arrange(desc(cfr)) %>%
  slice_head(n = 10)

View(top_cfr_all)


top_cfr <- mortality_analysis %>%
  filter(confirmed >= 1000) %>%
  arrange(desc(cfr)) %>%
  slice_head(n = 10)

View(top_cfr)


top_deaths_plot <- ggplot(
  top_deaths,
  aes(
    x = reorder(country, deaths),
    y = deaths
  )
) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Top 10 Countries by Reported Deaths",
    subtitle = "Historical COVID-19 Dataset",
    x = "Country",
    y = "Total Deaths"
  ) +
  theme_minimal()

print(top_deaths_plot)

top_cfr_plot <- ggplot(
  top_cfr,
  aes(
    x = reorder(country, cfr),
    y = cfr
  )
) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Top 10 Countries by Case Fatality Ratio",
    subtitle = "Countries with at least 1,000 confirmed cases",
    x = "Country",
    y = "Case Fatality Ratio (%)"
  ) +
  theme_minimal()

print(top_cfr_plot)