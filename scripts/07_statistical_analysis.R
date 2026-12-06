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


summary(log_model)
