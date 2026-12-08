library(tidyverse)

covid <- readRDS(
  "data/processed/covid_features.rds"
)

pearson_test <- cor.test(
  covid$confirmed,
  covid$deaths,
  method = "pearson",
  alternative = "two.sided",
  conf.level = 0.95
)

print(pearson_test)

spearman_test <- cor.test(
  covid$confirmed,
  covid$deaths,
  method = "spearman",
  alternative = "two.sided",
  exact = FALSE
)

print(spearman_test)

hypothesis_results <- tibble(
  method = c("Pearson", "Spearman"),
  
  correlation = c(
    unname(pearson_test$estimate),
    unname(spearman_test$estimate)
  ),
  
  p_value = c(
    pearson_test$p.value,
    spearman_test$p.value
  )
) %>%
  mutate(
    significance_level = 0.05,
    
    decision = if_else(
      p_value <= significance_level,
      "Reject H0",
      "Fail to reject H0"
    )
  )

View(hypothesis_results)

covid_without_us <- covid %>%
  filter(country != "US")


correlation_sensitivity <- tibble(
  dataset = c(
    "All countries",
    "Without US"
  ),
  
  observations = c(
    nrow(covid),
    nrow(covid_without_us)
  ),
  
  pearson = c(
    cor(covid$confirmed, covid$deaths),
    
    cor(
      covid_without_us$confirmed,
      covid_without_us$deaths
    )
  ),
  
  spearman = c(
    cor(
      covid$confirmed,
      covid$deaths,
      method = "spearman"
    ),
    
    cor(
      covid_without_us$confirmed,
      covid_without_us$deaths,
      method = "spearman"
    )
  )
)

View(correlation_sensitivity)

write_csv(
  hypothesis_results,
  "results/hypothesis_results.csv"
)

write_csv(
  correlation_sensitivity,
  "results/correlation_sensitivity.csv"
)

# Simple Linear Regression

linear_model <- lm(
  deaths ~ confirmed,
  data = covid
)

summary(linear_model)

coef(linear_model)

intercept <- coef(linear_model)[1]

slope <- coef(linear_model)[2]

intercept
slope

model_summary <- summary(linear_model)

model_summary$r.squared

model_summary$adj.r.squared

model_summary$sigma


regression_results <- covid %>%
  select(
    country,
    confirmed,
    deaths
  ) %>%
  mutate(
    predicted_deaths = fitted(linear_model),
    
    residual = residuals(linear_model)
  )

View(regression_results)


# Residuals vs Fitted
plot(linear_model, which = 1)

# Normal Q-Q Plot
plot(linear_model, which = 2)

# Cook's Distance
plot(linear_model, which = 4)

write_csv(
  regression_results,
  "results/linear_regression_results.csv"
)

saveRDS(
  linear_model,
  "results/linear_model.rds"
)




## Log-transformed Linear Regression ##
covid_log <- covid %>%
  mutate(
    log_confirmed = log10(confirmed + 1),
    log_deaths = log10(deaths + 1)
  )

head(covid_log)

log_model <- lm(
  log_deaths ~ log_confirmed,
  data = covid_log
)

summary(log_model)

log_summary <- summary(log_model)

coef(log_model)

log_summary$r.squared

log_summary$adj.r.squared

log_summary$sigma

log_regression_plot <- ggplot(
  covid_log,
  aes(x = log_confirmed, y = log_deaths)
) +
  geom_point(
    color = "steelblue",
    alpha = 0.7,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "firebrick",
    se = TRUE
  ) +
  labs(
    title = "Log-transformed Linear Regression",
    x = "log10(Confirmed + 1)",
    y = "log10(Deaths + 1)"
  ) +
  theme_minimal()

print(log_regression_plot)

par(mfrow = c(2, 2))

plot(linear_model, which = 1)
plot(linear_model, which = 2)

plot(log_model, which = 1)
plot(log_model, which = 2)

par(mfrow = c(1, 1))

shapiro.test(residuals(linear_model))

shapiro.test(residuals(log_model))


saveRDS(
  log_model,
  "results/log_model.rds"
)

ggsave(
  "visualizations/log_regression.png",
  plot = log_regression_plot,
  width = 10,
  height = 6,
  dpi = 300
)



smearing_factor <- mean(
  10^residuals(log_model)
)

10^predict(log_model) * smearing_factor - 1
# Cross-validation configuration

set.seed(42)

k <- 10

fold_id <- sample(
  rep(
    1:k,
    length.out = nrow(covid_log)
  )
)

table(fold_id)

cv_results <- tibble()

for (i in 1:k) {
  
  # Split training and testing data
  
  train_data <- covid_log[fold_id != i, ]
  
  test_data <- covid_log[fold_id == i, ]
  
  
  # Linear Regression
  
  linear_cv_model <- lm(
    deaths ~ confirmed,
    data = train_data
  )
  
  linear_predictions <- predict(
    linear_cv_model,
    newdata = test_data
  )
  
  
  # Log-transformed Regression
  
  log_cv_model <- lm(
    log_deaths ~ log_confirmed,
    data = train_data
  )
  
  log_predictions <- predict(
    log_cv_model,
    newdata = test_data
  )
  
  
  # Direct back transformation
  
  naive_predictions <-
    10^log_predictions - 1
  
  
  # Smearing correction
  
  smearing_factor <- mean(
    10^residuals(log_cv_model)
  )
  
  corrected_predictions <-
    10^log_predictions *
    smearing_factor - 1
  
  
  # Store testing results
  
  fold_results <- tibble(
    fold = i,
    
    country = test_data$country,
    
    actual_deaths = test_data$deaths,
    
    linear = pmax(0, linear_predictions),
    
    log_naive = pmax(0, naive_predictions),
    
    log_smearing = pmax(0, corrected_predictions)
  )
  
  cv_results <- bind_rows(
    cv_results,
    fold_results
  )
}

View(cv_results)

dim(cv_results)

n_distinct(cv_results$country)

colSums(is.na(cv_results))

cv_long <- cv_results %>%
  pivot_longer(
    cols = c(
      linear,
      log_naive,
      log_smearing
    ),
    names_to = "model",
    values_to = "predicted_deaths"
  ) %>%
  mutate(
    error = actual_deaths - predicted_deaths
  )


model_comparison <- cv_long %>%
  group_by(model) %>%
  summarise(
    observations = n(),
    
    MAE = mean(abs(error)),
    
    RMSE = sqrt(mean(error^2)),
    
    mean_error = mean(error),
    
    .groups = "drop"
  ) %>%
  arrange(RMSE)

View(model_comparison)


model_metrics_long <- model_comparison %>%
  select(model, MAE, RMSE) %>%
  pivot_longer(
    cols = c(MAE, RMSE),
    names_to = "metric",
    values_to = "value"
  )

model_comparison_plot <- ggplot(
  model_metrics_long,
  aes(
    x = model,
    y = value,
    fill = metric
  )
) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c(
      "MAE" = "steelblue",
      "RMSE" = "darkorange"
    )
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  labs(
    title = "Regression Model Performance",
    subtitle = "10-Fold Cross-Validation",
    x = "Model",
    y = "Prediction Error",
    fill = "Metric"
  ) +
  theme_minimal()

print(model_comparison_plot)


write_csv(
  cv_results,
  "results/cross_validation_results.csv"
)

write_csv(
  model_comparison,
  "results/model_comparison.csv"
)

ggsave(
  "visualizations/model_comparison.png",
  plot = model_comparison_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# fix the problem that appear in the model 
# Initialize cross-validation
set.seed(42)

k <- 10

fold_id <- sample(
  rep(1:k, length.out = nrow(covid_log))
)

cv_results <- tibble()

# Cross-validation loop
for (i in 1:k) {
  
  train_data <- covid_log[fold_id != i, ]
  test_data <- covid_log[fold_id == i, ]
  
  # Linear Regression
  linear_cv_model <- lm(
    deaths ~ confirmed,
    data = train_data
  )
  
  linear_predictions <- predict(
    linear_cv_model,
    newdata = test_data
  )
  
  # Log Regression
  log_cv_model <- lm(
    log_deaths ~ log_confirmed,
    data = train_data
  )
  
  log_predictions <- predict(
    log_cv_model,
    newdata = test_data
  )
  
  naive_predictions <- 10^log_predictions - 1
  
  # Smearing Correction
  smearing_factor <- mean(
    10^residuals(log_cv_model)
  )
  
  corrected_predictions <-
    10^log_predictions * smearing_factor - 1
  
  # Store results
  fold_results <- tibble(
    fold = i,
    country = test_data$country,
    actual_deaths = test_data$deaths,
    linear = pmax(0, linear_predictions),
    log_naive = pmax(0, naive_predictions),
    log_smearing = pmax(0, corrected_predictions)
  )
  
  cv_results <- bind_rows(
    cv_results,
    fold_results
  )
}

# Data Validation
stopifnot(
  nrow(cv_results) == nrow(covid_log),
  n_distinct(cv_results$country) == nrow(covid_log),
  sum(duplicated(cv_results)) == 0,
  sum(is.na(cv_results)) == 0,
  n_distinct(cv_results$fold) == k
)

# Display results
dim(cv_results)
table(cv_results$fold)
View(cv_results)


regional_stat_data <- covid %>%
  mutate(
    cfr = deaths / confirmed * 100
  ) %>%
  select(
    country,
    who_region,
    confirmed,
    cfr
  )

head(regional_stat_data)


regional_stat_summary <- regional_stat_data %>%
  group_by(who_region) %>%
  summarise(
    countries = n(),
    mean_cfr = mean(cfr),
    median_cfr = median(cfr),
    sd_cfr = sd(cfr),
    iqr_cfr = IQR(cfr),
    min_cfr = min(cfr),
    max_cfr = max(cfr),
    .groups = "drop"
  )

View(regional_stat_summary)


regional_cfr_boxplot <- ggplot(
  regional_stat_data,
  aes(
    x = who_region,
    y = cfr,
    fill = who_region
  )
) +
  geom_boxplot(alpha = 0.7) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  labs(
    title = "Distribution of Case Fatality Ratios",
    subtitle = "Comparison across WHO regions",
    x = "WHO Region",
    y = "Case Fatality Ratio"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(regional_cfr_boxplot)

regional_test <- kruskal.test(
  cfr ~ who_region,
  data = regional_stat_data
)

print(regional_test)


if (regional_test$p.value < 0.05) {
  
  pairwise_results <- pairwise.wilcox.test(
    regional_stat_data$cfr,
    regional_stat_data$who_region,
    p.adjust.method = "holm",
    exact = FALSE
  )
  
  print(pairwise_results)
}


regional_filtered <- regional_stat_data %>%
  filter(confirmed >= 1000)

regional_sensitivity_test <- kruskal.test(
  cfr ~ who_region,
  data = regional_filtered
)

print(regional_sensitivity_test)


write_csv(
  regional_stat_summary,
  "results/regional_stat_summary.csv"
)

ggsave(
  "visualizations/regional_cfr_boxplot.png",
  plot = regional_cfr_boxplot,
  width = 10,
  height = 6,
  dpi = 300
)

print(regional_test)

print(regional_sensitivity_test)
print(pairwise_results)


H <- as.numeric(regional_test$statistic)

k_regions <- n_distinct(
  regional_stat_data$who_region
)

n <- nrow(regional_stat_data)

effect_size <- (H - k_regions + 1) /
  (n - k_regions)

effect_size



regional_test_results <- tibble(
  analysis = c(
    "All countries",
    "Confirmed cases >= 1000"
  ),
  
  statistic = c(
    as.numeric(regional_test$statistic),
    as.numeric(regional_sensitivity_test$statistic)
  ),
  
  p_value = c(
    regional_test$p.value,
    regional_sensitivity_test$p.value
  )
) %>%
  mutate(
    significant = p_value < 0.05
  )

write_csv(
  regional_test_results,
  "results/regional_test_results.csv"
)

write_csv(
  as.data.frame(pairwise_results$p.value) %>%
    rownames_to_column("region"),
  "results/regional_pairwise_results.csv"
)

saveRDS(
  regional_test,
  "results/regional_test.rds"
)
