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

