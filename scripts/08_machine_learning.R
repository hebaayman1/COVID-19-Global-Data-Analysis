library(tidyverse)
library(cluster)

covid <- readRDS(
  "data/processed/covid_features.rds"
)


#install cluster library 
#install.packages("cluster")

clustering_data <- covid %>%
  transmute(
    country,
    who_region,
    
    cfr = deaths / confirmed * 100,
    
    recovery_rate =
      recovered / confirmed * 100,
    
    weekly_growth_pct =
      weekly_change / confirmed_last_week * 100,
    
    zero_recovered_flag,
    negative_growth_flag
  )

View(clustering_data)

cluster_features <- clustering_data %>%
  select(
    cfr,
    recovery_rate,
    weekly_growth_pct
  )

head(cluster_features)

summary(cluster_features)

colSums(is.na(cluster_features))

cluster_scaled <- scale(cluster_features)

head(cluster_scaled)

colMeans(cluster_scaled)

apply(cluster_scaled, 2, sd)

summary(cluster_scaled)

dim(cluster_scaled)

stopifnot(
  all(is.finite(cluster_scaled)),
  nrow(cluster_scaled) == nrow(covid)
)


set.seed(42)

k_values <- 1:8

kmeans_models <- lapply(k_values, function(k) {
  kmeans(
    cluster_scaled,
    centers = k,
    nstart = 50,
    iter.max = 100
  )
})

wcss <- sapply(
  kmeans_models,
  function(model) model$tot.withinss
)

elbow_results <- tibble(
  k = k_values,
  wcss = wcss
)

View(elbow_results)

elbow_plot <- ggplot(
  elbow_results,
  aes(x = k, y = wcss)
) +
  geom_line(color = "steelblue") +
  geom_point(
    color = "steelblue",
    size = 3
  ) +
  scale_x_continuous(breaks = 1:8) +
  labs(
    title = "Elbow Method for Optimal K",
    x = "Number of Clusters (K)",
    y = "Within-Cluster Sum of Squares"
  ) +
  theme_minimal()

print(elbow_plot)


distance_matrix <- dist(cluster_scaled)

silhouette_scores <- sapply(
  2:8,
  function(k) {
    
    model <- kmeans_models[[k]]
    
    sil <- silhouette(
      model$cluster,
      distance_matrix
    )
    
    mean(sil[, 3])
  }
)

silhouette_results <- tibble(
  k = 2:8,
  silhouette_score = silhouette_scores
)

View(silhouette_results)


##
silhouette_plot <- ggplot(
  silhouette_results,
  aes(x = k, y = silhouette_score)
) +
  geom_line(color = "seagreen") +
  geom_point(
    color = "seagreen",
    size = 3
  ) +
  scale_x_continuous(breaks = 2:8) +
  labs(
    title = "Silhouette Analysis",
    x = "Number of Clusters (K)",
    y = "Average Silhouette Score"
  ) +
  theme_minimal()

print(silhouette_plot)
silhouette_results %>%
  slice_max(
    silhouette_score,
    n = 1,
    with_ties = FALSE
  )


write_csv(
  elbow_results,
  "results/elbow_results.csv"
)

write_csv(
  silhouette_results,
  "results/silhouette_results.csv"
)

ggsave(
  "visualizations/elbow_method.png",
  plot = elbow_plot,
  width = 8,
  height = 5,
  dpi = 300
)

ggsave(
  "visualizations/silhouette_analysis.png",
  plot = silhouette_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
optimal_k <- 4

final_model <- kmeans_models[[optimal_k]]

print(final_model)
# Number of countries in each cluster
final_model$size

# Cluster centers
final_model$centers

# Within-cluster sum of squares
final_model$tot.withinss

# Between-cluster variance proportion
final_model$betweenss /
  final_model$totss


clustered_countries <- clustering_data %>%
  mutate(
    cluster = factor(final_model$cluster)
  )

View(clustered_countries)

clustered_countries %>%
  count(cluster) %>%
  mutate(
    percentage = n / sum(n) * 100
  )
stopifnot(
  nrow(clustered_countries) == 187,
  n_distinct(clustered_countries$country) == 187,
  n_distinct(clustered_countries$cluster) == 4,
  !anyNA(clustered_countries$cluster)
)

cluster_profile <- clustered_countries %>%
  group_by(cluster) %>%
  summarise(
    countries = n(),
    
    mean_cfr = mean(cfr),
    median_cfr = median(cfr),
    
    mean_recovery = mean(recovery_rate),
    median_recovery = median(recovery_rate),
    
    mean_growth = mean(weekly_growth_pct),
    median_growth = median(weekly_growth_pct),
    
    zero_recovered_countries =
      sum(zero_recovered_flag),
    
    negative_growth_countries =
      sum(negative_growth_flag),
    
    .groups = "drop"
  ) %>%
  mutate(
    country_share_pct =
      countries / sum(countries) * 100
  )

View(cluster_profile)

cluster_centers <- as.data.frame(
  final_model$centers
) %>%
  rownames_to_column("cluster") %>%
  pivot_longer(
    cols = -cluster,
    names_to = "feature",
    values_to = "z_score"
  )

View(cluster_centers)

cluster_profile_plot <- ggplot(
  cluster_centers,
  aes(
    x = feature,
    y = cluster,
    fill = z_score
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(z_score, 2)),
    size = 4
  ) +
  scale_fill_gradient2(
    low = "steelblue",
    mid = "white",
    high = "firebrick",
    midpoint = 0
  ) +
  labs(
    title = "COVID-19 Cluster Profiles",
    subtitle = "Standardized cluster centers",
    x = "Feature",
    y = "Cluster",
    fill = "Z-score"
  ) +
  theme_minimal()

print(cluster_profile_plot)

cluster_regions <- clustered_countries %>%
  count(cluster, who_region) %>%
  group_by(cluster) %>%
  mutate(
    percentage = n / sum(n) * 100
  ) %>%
  ungroup()

View(cluster_regions)

cluster_regions_plot <- ggplot(
  cluster_regions,
  aes(
    x = cluster,
    y = percentage,
    fill = who_region
  )
) +
  geom_col() +
  labs(
    title = "WHO Region Composition by Cluster",
    x = "Cluster",
    y = "Percentage of Countries",
    fill = "WHO Region"
  ) +
  scale_y_continuous(
    labels = scales::label_number(suffix = "%")
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(cluster_regions_plot)

final_silhouette <- silhouette(
  final_model$cluster,
  dist(cluster_scaled)
)


clustered_countries <- clustered_countries %>%
  mutate(
    silhouette_width = final_silhouette[, 3]
  )


cluster_quality <- clustered_countries %>%
  group_by(cluster) %>%
  summarise(
    countries = n(),
    
    mean_silhouette =
      mean(silhouette_width),
    
    min_silhouette =
      min(silhouette_width),
    
    negative_silhouette =
      sum(silhouette_width < 0),
    
    .groups = "drop"
  )

View(cluster_quality)


uncertain_countries <- clustered_countries %>%
  filter(silhouette_width < 0) %>%
  arrange(silhouette_width)

View(uncertain_countries)


pca_model <- prcomp(
  cluster_scaled,
  center = FALSE,
  scale. = FALSE
)

summary(pca_model)

explained_variance <-
  pca_model$sdev^2 /
  sum(pca_model$sdev^2) * 100

explained_variance

sum(explained_variance[1:2])


pca_model$rotation


pca_data <- as.data.frame(
  pca_model$x
) %>%
  mutate(
    country = clustered_countries$country,
    who_region = clustered_countries$who_region,
    cluster = clustered_countries$cluster
  )

View(pca_data)


pca_plot <- ggplot(
  pca_data,
  aes(
    x = PC1,
    y = PC2,
    color = cluster
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "COVID-19 Country Clustering",
    subtitle = "K-Means Clustering (K = 4)",
    
    x = paste0(
      "PC1 (",
      round(explained_variance[1], 2),
      "%)"
    ),
    
    y = paste0(
      "PC2 (",
      round(explained_variance[2], 2),
      "%)"
    ),
    
    color = "Cluster"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(pca_plot)


write_csv(
  clustered_countries,
  "results/clustered_countries.csv"
)

write_csv(
  cluster_profile,
  "results/cluster_profile.csv"
)

write_csv(
  cluster_centers,
  "results/cluster_centers.csv"
)

write_csv(
  cluster_regions,
  "results/cluster_regions.csv"
)

write_csv(
  cluster_quality,
  "results/cluster_quality.csv"
)

write_csv(
  pca_data,
  "results/pca_data.csv"
)

saveRDS(
  final_model,
  "results/kmeans_model.rds"
)

saveRDS(
  pca_model,
  "results/pca_model.rds"
)

saveRDS(
  list(
    features = colnames(cluster_scaled),
    center = attr(cluster_scaled, "scaled:center"),
    scale = attr(cluster_scaled, "scaled:scale")
  ),
  "results/clustering_preprocessing.rds"
)

ggsave(
  "visualizations/cluster_profiles.png",
  plot = cluster_profile_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/cluster_regions.png",
  plot = cluster_regions_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  "visualizations/pca_clusters.png",
  plot = pca_plot,
  width = 10,
  height = 7,
  dpi = 300
)


summary(pca_model)


#install.packages("mclust")

# Define Sensitivity Scenarios


cluster_feature_names <- c(
  "cfr",
  "recovery_rate",
  "weekly_growth_pct"
)

scenarios <- list(
  
  original = clustered_countries,
  
  no_zero_recoveries = clustered_countries %>%
    filter(!zero_recovered_flag),
  
  no_extreme_growth = clustered_countries %>%
    filter(weekly_growth_pct <= 100),
  
  exclude_both = clustered_countries %>%
    filter(
      !zero_recovered_flag,
      weekly_growth_pct <= 100
    ),
  
  minimum_weekly_cases = clustered_countries %>%
    semi_join(
      covid %>%
        filter(confirmed_last_week >= 1000),
      by = "country"
    )
)


evaluate_scenario <- function(data, scenario_name) {
  
  features <- data %>%
    select(all_of(cluster_feature_names))
  
  scaled <- scale(features)
  
  distances <- dist(scaled)
  
  set.seed(42)
  
  k_values <- 2:8
  
  models <- lapply(k_values, function(k) {
    kmeans(
      scaled,
      centers = k,
      nstart = 50,
      iter.max = 100
    )
  })
  
  scores <- sapply(models, function(model) {
    
    sil <- cluster::silhouette(
      model$cluster,
      distances
    )
    
    mean(sil[, 3])
  })
  
  best_index <- which.max(scores)
  
  model_k4 <- models[[which(k_values == 4)]]
  
  ari <- mclust::adjustedRandIndex(
    data$cluster,
    model_k4$cluster
  )
  
  tibble(
    scenario = scenario_name,
    countries = nrow(data),
    best_k = k_values[best_index],
    best_silhouette = scores[best_index],
    silhouette_k4 = scores[k_values == 4],
    ari_k4 = ari
  )
}

sensitivity_results <- bind_rows(
  lapply(names(scenarios), function(name) {
    
    evaluate_scenario(
      scenarios[[name]],
      name
    )
  })
)

View(sensitivity_results)

set.seed(42)

n_runs <- 50

stability_ari <- numeric(n_runs)

for (i in 1:n_runs) {
  
  sample_index <- sample(
    seq_len(nrow(clustered_countries)),
    size = floor(
      0.8 * nrow(clustered_countries)
    ),
    replace = FALSE
  )
  
  sample_data <- clustered_countries[
    sample_index, 
  ]
  
  sample_features <- sample_data %>%
    select(all_of(cluster_feature_names))
  
  sample_scaled <- scale(sample_features)
  
  sample_model <- kmeans(
    sample_scaled,
    centers = 4,
    nstart = 50,
    iter.max = 100
  )
  
  stability_ari[i] <-
    mclust::adjustedRandIndex(
      sample_data$cluster,
      sample_model$cluster
    )
}

stability_results <- tibble(
  run = 1:n_runs,
  ari = stability_ari
)

summary(stability_results$ari)


stability_plot <- ggplot(
  stability_results,
  aes(x = ari)
) +
  geom_histogram(
    bins = 15,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "K-Means Cluster Stability",
    subtitle = "50 runs using 80% random subsamples",
    x = "Adjusted Rand Index",
    y = "Frequency"
  ) +
  theme_minimal()

print(stability_plot)


write_csv(
  sensitivity_results,
  "results/cluster_sensitivity.csv"
)

write_csv(
  stability_results,
  "results/cluster_stability.csv"
)

ggsave(
  "visualizations/cluster_stability.png",
  plot = stability_plot,
  width = 8,
  height = 5,
  dpi = 300
)


