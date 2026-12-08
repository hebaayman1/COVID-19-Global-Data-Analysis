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