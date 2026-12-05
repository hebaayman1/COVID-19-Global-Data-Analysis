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


write_csv(
  top_deaths,
  "results/top_10_deaths.csv"
)

write_csv(
  top_cfr_all,
  "results/top_10_cfr_all.csv"
)

write_csv(
  top_cfr,
  "results/top_10_cfr.csv"
)

ggsave(
  "visualizations/top_10_deaths.png",
  plot = top_deaths_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/top_10_cfr.png",
  plot = top_cfr_plot,
  width = 10,
  height = 6,
  dpi = 300
)

recovery_analysis <- covid %>%
  mutate(
    recovery_rate = recovered / confirmed * 100
  ) %>%
  select(
    country,
    who_region,
    confirmed,
    recovered,
    recovery_rate,
    zero_recovered_flag
  )
recovery_summary <- recovery_analysis %>%
  summarise(
    min_rate = min(recovery_rate),
    median_rate = median(recovery_rate),
    mean_rate = mean(recovery_rate),
    max_rate = max(recovery_rate),
    sd_rate = sd(recovery_rate),
    zero_recovery_countries = sum(recovery_rate == 0),
    full_recovery_countries = sum(recovery_rate == 100)
  )

View(recovery_summary)

top_recovery <- recovery_analysis %>%
  filter(confirmed >= 1000) %>%
  arrange(desc(recovery_rate)) %>%
  slice_head(n = 10)

View(top_recovery)


lowest_recovery <- recovery_analysis %>%
  filter(confirmed >= 1000) %>%
  arrange(recovery_rate) %>%
  slice_head(n = 10)

View(lowest_recovery)


top_recovery_plot <- ggplot(
  top_recovery,
  aes(
    x = reorder(country, recovery_rate),
    y = recovery_rate
  )
) +
  geom_col(fill = "seagreen") +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Top 10 Countries by Recovery Rate",
    subtitle = "Countries with at least 1,000 confirmed cases",
    x = "Country",
    y = "Recovery Rate (%)"
  ) +
  theme_minimal()

print(top_recovery_plot)

recovery_distribution_plot <- ggplot(
  recovery_analysis,
  aes(x = recovery_rate)
) +
  geom_histogram(
    binwidth = 5,
    boundary = 0,
    fill = "seagreen",
    color = "white"
  ) +
  scale_x_continuous(
    breaks = seq(0, 100, 10),
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Distribution of Recovery Rates",
    x = "Recovery Rate (%)",
    y = "Number of Countries"
  ) +
  theme_minimal()

print(recovery_distribution_plot)

write_csv(
  recovery_summary,
  "results/recovery_summary.csv"
)

write_csv(
  top_recovery,
  "results/top_10_recovery.csv"
)

write_csv(
  lowest_recovery,
  "results/lowest_10_recovery.csv"
)

ggsave(
  "visualizations/top_10_recovery.png",
  plot = top_recovery_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/recovery_distribution.png",
  plot = recovery_distribution_plot,
  width = 10,
  height = 6,
  dpi = 300
)


active_analysis <- covid %>%
  select(
    country,
    who_region,
    confirmed,
    deaths,
    recovered,
    active,
    active_case_pct,
    zero_recovered_flag
  )

View(active_analysis)

active_summary <- active_analysis %>%
  summarise(
    min_rate = min(active_case_pct),
    median_rate = median(active_case_pct),
    mean_rate = mean(active_case_pct),
    max_rate = max(active_case_pct),
    sd_rate = sd(active_case_pct),
    zero_active_countries = sum(active == 0),
    full_active_countries = sum(active_case_pct == 100)
  )

View(active_summary)

top_active <- active_analysis %>%
  arrange(desc(active)) %>%
  slice_head(n = 10)

View(top_active)

top_active_pct <- active_analysis %>%
  filter(confirmed >= 1000) %>%
  arrange(desc(active_case_pct)) %>%
  slice_head(n = 10)

View(top_active_pct)


top_active_sensitivity <- active_analysis %>%
  filter(
    confirmed >= 1000,
    zero_recovered_flag == FALSE
  ) %>%
  arrange(desc(active_case_pct)) %>%
  slice_head(n = 10)

View(top_active_sensitivity)


top_active_plot <- ggplot(
  top_active,
  aes(
    x = reorder(country, active),
    y = active
  )
) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Top 10 Countries by Active Cases",
    subtitle = "Historical COVID-19 Dataset",
    x = "Country",
    y = "Active Cases"
  ) +
  theme_minimal()

print(top_active_plot)


top_active_pct_plot <- ggplot(
  top_active_pct,
  aes(
    x = reorder(country, active_case_pct),
    y = active_case_pct,
    fill = zero_recovered_flag
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "FALSE" = "darkorange",
      "TRUE" = "firebrick"
    ),
    labels = c(
      "Reported recoveries",
      "Zero reported recoveries"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Top 10 Countries by Active Case Percentage",
    subtitle = "Countries with at least 1,000 confirmed cases",
    x = "Country",
    y = "Active Case Percentage",
    fill = "Recovery Reporting"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(top_active_pct_plot)

active_distribution_plot <- ggplot(
  active_analysis,
  aes(x = active_case_pct)
) +
  geom_histogram(
    binwidth = 5,
    boundary = 0,
    fill = "darkorange",
    color = "white"
  ) +
  scale_x_continuous(
    breaks = seq(0, 100, 10),
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Distribution of Active Case Percentages",
    x = "Active Case Percentage",
    y = "Number of Countries"
  ) +
  theme_minimal()

print(active_distribution_plot)

write_csv(
  active_summary,
  "results/active_summary.csv"
)

write_csv(
  top_active,
  "results/top_10_active.csv"
)

write_csv(
  top_active_pct,
  "results/top_10_active_pct.csv"
)

write_csv(
  top_active_sensitivity,
  "results/top_10_active_sensitivity.csv"
)

ggsave(
  "visualizations/top_10_active.png",
  plot = top_active_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/top_10_active_pct.png",
  plot = top_active_pct_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/active_distribution.png",
  plot = active_distribution_plot,
  width = 10,
  height = 6,
  dpi = 300
)