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


# WHO

region_summary <- covid %>%
  group_by(who_region) %>%
  summarise(
    countries = n_distinct(country),
    total_confirmed = sum(confirmed),
    total_deaths = sum(deaths),
    total_recovered = sum(recovered),
    total_active = sum(active),
    total_new_cases = sum(new_cases),
    total_new_deaths = sum(new_deaths),
    total_new_recovered = sum(new_recovered),
    zero_recovered_countries = sum(zero_recovered_flag),
    .groups = "drop"
  ) %>%
  arrange(desc(total_confirmed))

View(region_summary)


region_summary <- region_summary %>%
  mutate(
    cfr = total_deaths / total_confirmed * 100,
    
    recovery_rate =
      total_recovered / total_confirmed * 100,
    
    active_rate =
      total_active / total_confirmed * 100,
    
    global_share_pct =
      total_confirmed / sum(total_confirmed) * 100
  )

View(region_summary)

regional_confirmed_plot <- ggplot(
  region_summary,
  aes(
    x = reorder(who_region, total_confirmed),
    y = total_confirmed
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Confirmed Cases by WHO Region",
    x = "WHO Region",
    y = "Confirmed Cases"
  ) +
  theme_minimal()

print(regional_confirmed_plot)

regional_status <- region_summary %>%
  select(
    who_region,
    cfr,
    recovery_rate,
    active_rate
  ) %>%
  pivot_longer(
    cols = c(cfr, recovery_rate, active_rate),
    names_to = "case_type",
    values_to = "percentage"
  )

View(regional_status)

regional_status_plot <- ggplot(
  regional_status,
  aes(
    x = who_region,
    y = percentage,
    fill = case_type
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "cfr" = "firebrick",
      "recovery_rate" = "seagreen",
      "active_rate" = "darkorange"
    ),
    breaks = c(
      "cfr",
      "recovery_rate",
      "active_rate"
    ),
    labels = c(
      "Deaths",
      "Recovered",
      "Active"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "COVID-19 Case Status by WHO Region",
    x = "WHO Region",
    y = "Percentage",
    fill = "Case Status"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(regional_status_plot)

regional_cfr_plot <- ggplot(
  region_summary,
  aes(
    x = reorder(who_region, cfr),
    y = cfr
  )
) +
  geom_col(fill = "firebrick") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Case Fatality Ratio by WHO Region",
    x = "WHO Region",
    y = "Case Fatality Ratio (%)"
  ) +
  theme_minimal()

print(regional_cfr_plot)


region_summary %>%
  summarise(
    countries = sum(countries),
    regions = n(),
    confirmed = sum(total_confirmed),
    deaths = sum(total_deaths),
    recovered = sum(total_recovered),
    active = sum(total_active),
    global_share = sum(global_share_pct)
  )

write_csv(
  region_summary,
  "results/region_summary.csv"
)

write_csv(
  regional_status,
  "results/regional_status.csv"
)

ggsave(
  "visualizations/regional_confirmed.png",
  plot = regional_confirmed_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/regional_status.png",
  plot = regional_status_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/regional_cfr.png",
  plot = regional_cfr_plot,
  width = 10,
  height = 6,
  dpi = 300
)


#Prepare Weekly Growth Data

growth_analysis <- covid %>%
  select(
    country,
    who_region,
    confirmed,
    confirmed_last_week,
    weekly_change,
    weekly_growth_pct,
    negative_growth_flag
  ) %>%
  mutate(
    calculated_change =
      confirmed - confirmed_last_week,
    
    calculated_growth_pct =
      calculated_change / confirmed_last_week * 100
  )

View(growth_analysis)

global_growth <- growth_analysis %>%
  summarise(
    total_last_week = sum(confirmed_last_week),
    total_current = sum(confirmed),
    total_weekly_change = sum(calculated_change),
    
    global_growth_pct =
      total_weekly_change / total_last_week * 100,
    
    increasing_countries = sum(calculated_change > 0),
    
    decreasing_countries = sum(calculated_change < 0),
    
    unchanged_countries = sum(calculated_change == 0)
  )

View(global_growth)

top_weekly_change <- growth_analysis %>%
  arrange(desc(calculated_change)) %>%
  slice_head(n = 10)

View(top_weekly_change)

top_growth_all <- growth_analysis %>%
  arrange(desc(calculated_growth_pct)) %>%
  slice_head(n = 10)

View(top_growth_all)

top_growth <- growth_analysis %>%
  filter(confirmed_last_week >= 1000) %>%
  arrange(desc(calculated_growth_pct)) %>%
  slice_head(n = 10)

View(top_growth)


regional_growth <- growth_analysis %>%
  group_by(who_region) %>%
  summarise(
    countries = n(),
    total_last_week = sum(confirmed_last_week),
    total_current = sum(confirmed),
    total_weekly_change = sum(calculated_change),
    
    growth_pct =
      total_weekly_change / total_last_week * 100,
    
    .groups = "drop"
  ) %>%
  arrange(desc(growth_pct))

View(regional_growth)


weekly_change_plot <- ggplot(
  top_weekly_change,
  aes(
    x = reorder(country, calculated_change),
    y = calculated_change
  )
) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Top 10 Countries by Weekly Case Increase",
    x = "Country",
    y = "Weekly Case Increase"
  ) +
  theme_minimal()

print(weekly_change_plot)

weekly_growth_plot <- ggplot(
  top_growth,
  aes(
    x = reorder(country, calculated_growth_pct),
    y = calculated_growth_pct
  )
) +
  geom_col(fill = "purple4") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Top 10 Countries by Weekly Growth Rate",
    subtitle = "At least 1,000 confirmed cases in the previous week",
    x = "Country",
    y = "Weekly Growth Rate (%)"
  ) +
  theme_minimal()

print(weekly_growth_plot)

regional_growth_plot <- ggplot(
  regional_growth,
  aes(
    x = reorder(who_region, growth_pct),
    y = growth_pct
  )
) +
  geom_col(fill = "purple4") +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Weekly COVID-19 Growth by WHO Region",
    x = "WHO Region",
    y = "Weekly Growth Rate (%)"
  ) +
  theme_minimal()

print(regional_growth_plot)

negative_growth <- growth_analysis %>%
  filter(calculated_change < 0)

View(negative_growth)

write_csv(
  global_growth,
  "results/global_growth.csv"
)

write_csv(
  top_weekly_change,
  "results/top_10_weekly_change.csv"
)

write_csv(
  top_growth_all,
  "results/top_10_growth_all.csv"
)

write_csv(
  top_growth,
  "results/top_10_growth.csv"
)

write_csv(
  regional_growth,
  "results/regional_growth.csv"
)

ggsave(
  "visualizations/weekly_change.png",
  plot = weekly_change_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/weekly_growth.png",
  plot = weekly_growth_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/regional_growth.png",
  plot = regional_growth_plot,
  width = 10,
  height = 6,
  dpi = 300
)

########################################

library(tidyverse)

covid <- readRDS(
  "data/processed/covid_features.rds"
)

#Correlation Analysis

correlation_data <- covid %>%
  select(
    confirmed,
    deaths,
    recovered,
    active,
    new_cases,
    new_deaths,
    new_recovered,
    weekly_change
  )

head(correlation_data)

pearson_matrix <- cor(
  correlation_data,
  method = "pearson"
)

round(pearson_matrix, 3)
spearman_matrix <- cor(
  correlation_data,
  method = "spearman"
)

round(spearman_matrix, 3)
cor(
  covid$confirmed,
  covid$deaths,
  method = "pearson"
)

cor(
  covid$confirmed,
  covid$deaths,
  method = "spearman"
)

confirmed_deaths_plot <- ggplot(
  covid,
  aes(x = confirmed, y = deaths)
) +
  geom_point(
    color = "steelblue",
    size = 2,
    alpha = 0.7
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "firebrick"
  ) +
  scale_x_continuous(
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Relationship Between Confirmed Cases and Deaths",
    x = "Confirmed Cases",
    y = "Reported Deaths"
  ) +
  theme_minimal()

print(confirmed_deaths_plot)


confirmed_deaths_log_plot <- ggplot(
  covid,
  aes(
    x = log10(confirmed + 1),
    y = log10(deaths + 1)
  )
) +
  geom_point(
    color = "steelblue",
    alpha = 0.7
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "firebrick"
  ) +
  labs(
    title = "Confirmed Cases vs Deaths",
    subtitle = "Log-transformed variables",
    x = "log10(Confirmed + 1)",
    y = "log10(Deaths + 1)"
  ) +
  theme_minimal()

print(confirmed_deaths_log_plot)

pearson_long <- as.data.frame(pearson_matrix) %>%
  rownames_to_column("variable_1") %>%
  pivot_longer(
    cols = -variable_1,
    names_to = "variable_2",
    values_to = "correlation"
  ) %>%
  mutate(method = "Pearson")
spearman_long <- as.data.frame(spearman_matrix) %>%
  rownames_to_column("variable_1") %>%
  pivot_longer(
    cols = -variable_1,
    names_to = "variable_2",
    values_to = "correlation"
  ) %>%
  mutate(method = "Spearman")
correlation_long <- bind_rows(
  pearson_long,
  spearman_long

)


correlation_heatmap <- ggplot(
  correlation_long,
  aes(
    x = variable_1,
    y = variable_2,
    fill = correlation
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(correlation, 2)),
    size = 3
  ) +
  scale_fill_gradient2(
    low = "firebrick",
    mid = "white",
    high = "steelblue",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  facet_wrap(~ method) +
  labs(
    title = "COVID-19 Correlation Analysis",
    subtitle = "Pearson vs Spearman Correlation",
    x = NULL,
    y = NULL,
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    aspect.ratio = 1,
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(correlation_heatmap)

rate_correlation_data <- covid %>%
  transmute(
    cfr = deaths / confirmed * 100,
    
    recovery_rate =
      recovered / confirmed * 100,
    
    active_case_pct,
    
    weekly_growth_pct =
      weekly_change / confirmed_last_week * 100
  )

rate_correlation_matrix <- cor(
  rate_correlation_data,
  method = "spearman"
)

round(rate_correlation_matrix, 3)
write_csv(
  correlation_long,
  "results/correlation_analysis.csv"
)

write_csv(
  as.data.frame(rate_correlation_matrix) %>%
    rownames_to_column("variable"),
  "results/rate_correlation.csv"
)

ggsave(
  "visualizations/correlation_heatmap.png",
  plot = correlation_heatmap,
  width = 14,
  height = 8,
  dpi = 300
)

ggsave(
  "visualizations/confirmed_deaths.png",
  plot = confirmed_deaths_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/confirmed_deaths_log.png",
  plot = confirmed_deaths_log_plot,
  width = 10,
  height = 6,
  dpi = 300
)


#install.packages(c("ggplot2", "S7", "rlang", "scales"))
