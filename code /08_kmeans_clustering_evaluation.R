library(dplyr)
library(tidyr)
library(lubridate)
library(cluster)
library(fpc)
library(ggplot2)
library(patchwork)
library(svglite)
library(cowplot)

set.seed(123)

cutoff_date <- as.Date("2010-12-01")

data_clean <- data_clean %>%
  mutate(
    InvoiceDate = as.Date(InvoiceDate)
  )

p1 <- data_clean %>%
  filter(
    !is.na(InvoiceDate),
    InvoiceDate < cutoff_date
  )

p2 <- data_clean %>%
  filter(
    !is.na(InvoiceDate),
    InvoiceDate >= cutoff_date
  )

stopifnot(nrow(p1) > 0)

frequency_table <- p1 %>%
  filter(!is.na(`Customer ID`)) %>%
  group_by(`Customer ID`) %>%
  summarise(
    Frequency = n_distinct(Invoice),
    .groups = "drop"
  )

diversity_table <- p1 %>%
  filter(
    !is.na(`Customer ID`),
    !is.na(Product_Category)
  ) %>%
  group_by(`Customer ID`) %>%
  summarise(
    Diversity = n_distinct(Product_Category),
    .groups = "drop"
  )

entropy_detail <- p1 %>%
  filter(
    !is.na(`Customer ID`),
    !is.na(Product_Category)
  ) %>%
  count(
    `Customer ID`,
    Product_Category,
    name = "PurchaseCount"
  ) %>%
  group_by(`Customer ID`) %>%
  mutate(
    Probability = PurchaseCount / sum(PurchaseCount)
  ) %>%
  ungroup()

entropy_table <- entropy_detail %>%
  group_by(`Customer ID`) %>%
  summarise(
    Entropy = -sum(Probability * log2(Probability)),
    .groups = "drop"
  )

customer_metrics_p1 <- frequency_table %>%
  inner_join(
    diversity_table,
    by = "Customer ID"
  ) %>%
  inner_join(
    entropy_table,
    by = "Customer ID"
  ) %>%
  filter(
    is.finite(Frequency),
    is.finite(Diversity),
    is.finite(Entropy)
  )

model_data <- customer_metrics_p1 %>%
  mutate(
    log_Frequency = log1p(Frequency)
  ) %>%
  filter(
    is.finite(log_Frequency),
    is.finite(Diversity)
  )

diversity_model_linear <- lm(
  Diversity ~ log_Frequency,
  data = model_data
)

diversity_model <- diversity_model_linear
selected_model_name <- "Linear"
model_comparison_F <- NULL
F_p_value <- NA_real_

AIC_linear <- AIC(diversity_model_linear)
AIC_quadratic <- NA_real_

if (
  nrow(model_data) > 3 &&
  n_distinct(model_data$log_Frequency) >= 3
) {
  diversity_model_quadratic <- lm(
    Diversity ~ log_Frequency + I(log_Frequency^2),
    data = model_data
  )

  model_comparison_F <- anova(
    diversity_model_linear,
    diversity_model_quadratic
  )

  F_p_value <- model_comparison_F$`Pr(>F)`[2]
  AIC_quadratic <- AIC(diversity_model_quadratic)

  if (
    is.finite(F_p_value) &&
    F_p_value < 0.05 &&
    AIC_quadratic < AIC_linear
  ) {
    diversity_model <- diversity_model_quadratic
    selected_model_name <- "Quadratic"
  }
}

customer_metrics_p1 <- customer_metrics_p1 %>%
  left_join(
    model_data %>%
      mutate(
        Diversity_Adjusted = as.numeric(
          residuals(diversity_model)
        )
      ) %>%
      select(
        `Customer ID`,
        Diversity_Adjusted
      ),
    by = "Customer ID"
  ) %>%
  mutate(
    Evenness = if_else(
      Diversity > 1,
      Entropy / log2(Diversity),
      NA_real_
    )
  )

fde_cluster_data <- customer_metrics_p1 %>%
  inner_join(
    model_data %>%
      select(
        `Customer ID`,
        log_Frequency
      ),
    by = "Customer ID"
  ) %>%
  select(
    `Customer ID`,
    log_Frequency,
    Diversity_Adjusted,
    Evenness
  ) %>%
  filter(
    is.finite(log_Frequency),
    is.finite(Diversity_Adjusted),
    is.finite(Evenness)
  ) %>%
  distinct(
    `Customer ID`,
    .keep_all = TRUE
  )

fde_matrix <- fde_cluster_data %>%
  select(
    log_Frequency,
    Diversity_Adjusted,
    Evenness
  ) %>%
  as.matrix()

if (nrow(fde_matrix) < 8) {
  stop("Insufficient customers for K-means with K = 3 to 8.")
}

if (
  any(!is.finite(fde_matrix)) ||
  any(apply(fde_matrix, 2, sd) == 0)
) {
  stop("Invalid clustering data or zero-variance variables.")
}

cluster_scaled <- scale(fde_matrix)
k_values <- 3:8

cat(
  "\nSelected model for Diversity adjustment:",
  selected_model_name,
  "\n"
)

cat("\nRows in P1:", nrow(p1), "\n")
cat("Rows in P2:", nrow(p2), "\n")

cat(
  "Customers with calculated metrics:",
  nrow(customer_metrics_p1),
  "\n"
)

cat(
  "Customers available for clustering:",
  nrow(fde_cluster_data),
  "\n"
)

cat(
  "Number of product categories in P1:",
  n_distinct(p1$Product_Category, na.rm = TRUE),
  "\n"
)

if (!is.null(model_comparison_F)) {
  cat("\nModel comparison using F-test:\n")
  print(model_comparison_F)
}

cat("\nAIC comparison:\n")

print(
  data.frame(
    Model = c("Linear", "Quadratic"),
    AIC = c(AIC_linear, AIC_quadratic)
  ),
  row.names = FALSE
)

set.seed(123)

distance_matrix <- dist(cluster_scaled)

cluster_evaluation_results <- lapply(k_values, function(k) {
  cat("Evaluating K-means for K =", k, "\n")

  km_model <- kmeans(
    cluster_scaled,
    centers = k,
    nstart = 50,
    iter.max = 100
  )

  n <- nrow(cluster_scaled)
  wcss <- km_model$tot.withinss

  silhouette_result <- cluster::silhouette(
    km_model$cluster,
    distance_matrix
  )

  average_silhouette <- mean(
    silhouette_result[, "sil_width"]
  )

  ch_index <- (
    (km_model$betweenss / (k - 1)) /
      (km_model$tot.withinss / (n - k))
  )

  cluster_centers <- km_model$centers

  within_scatter <- vapply(seq_len(k), function(j) {
    members <- cluster_scaled[
      km_model$cluster == j,
      ,
      drop = FALSE
    ]

    mean(
      sqrt(
        rowSums(
          sweep(
            members,
            2,
            cluster_centers[j, ],
            "-"
          )^2
        )
      )
    )
  }, numeric(1))

  center_distances <- as.matrix(
    dist(cluster_centers)
  )

  db_matrix <- outer(
    within_scatter,
    within_scatter,
    "+"
  ) / center_distances

  diag(db_matrix) <- NA_real_
  db_matrix[center_distances == 0] <- Inf
  diag(db_matrix) <- NA_real_

  db_index <- mean(
    apply(db_matrix, 1, max, na.rm = TRUE)
  )

  data.frame(
    K = k,
    WCSS = wcss,
    Average_Silhouette_Width = average_silhouette,
    Calinski_Harabasz_Index = ch_index,
    Davies_Bouldin_Index = db_index
  )
})

clustering_evaluation_table <- bind_rows(
  cluster_evaluation_results
)

plot_data <- clustering_evaluation_table

clustering_evaluation_table <- clustering_evaluation_table %>%
  mutate(
    WCSS = round(WCSS, 3),
    Average_Silhouette_Width = round(
      Average_Silhouette_Width, 4
    ),
    Calinski_Harabasz_Index = round(
      Calinski_Harabasz_Index, 3
    ),
    Davies_Bouldin_Index = round(
      Davies_Bouldin_Index, 4
    )
  )

set.seed(123)

clusterboot_k4 <- fpc::clusterboot(
  cluster_scaled,
  B = 500,
  bootmethod = "boot",
  clustermethod = fpc::kmeansCBI,
  krange = 4,
  scaling = FALSE,
  runs = 50,
  iter.max = 100,
  seed = 123
)

cluster_mean_frequency <- tapply(
  fde_cluster_data$log_Frequency,
  clusterboot_k4$partition,
  mean
)

cluster_order <- order(
  cluster_mean_frequency,
  decreasing = TRUE
)

cluster_stability_table <- data.frame(
  Cluster = paste0(
    "Cluster ",
    seq_along(cluster_order)
  ),
  Mean_Jaccard = round(
    as.numeric(clusterboot_k4$bootmean[cluster_order]),
    3
  )
)

cat(
  "\nTable 10. Bootstrap stability of the four-cluster K-means solution based on mean Jaccard similarity indices\n\n"
)

names(cluster_stability_table) <- c(
  "Cluster",
  "Mean Jaccard"
)

print(
  cluster_stability_table,
  row.names = FALSE
)

common_theme <- theme_bw(base_size = 16) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      hjust = 0.5
    ),
    axis.title = element_blank(),
    axis.text = element_text(
      color = "black",
      size = 11
    ),
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.6
    ),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_line(
      color = "black"
    ),
    plot.margin = margin(7, 7, 7, 7)
  )

plot_wcss <- ggplot(
  plot_data,
  aes(
    x = K,
    y = WCSS
  )
) +
  geom_line(
    color = "black",
    linewidth = 0.7
  ) +
  geom_point(
    color = "black",
    size = 2.5
  ) +
  scale_x_continuous(
    breaks = k_values
  ) +
  labs(
    title = "Within-Cluster Sum of Squares",
    x = NULL,
    y = NULL
  ) +
  common_theme

plot_silhouette <- ggplot(
  plot_data,
  aes(
    x = K,
    y = Average_Silhouette_Width
  )
) +
  geom_line(
    color = "black",
    linewidth = 0.7
  ) +
  geom_point(
    color = "black",
    size = 2.5
  ) +
  scale_x_continuous(
    breaks = k_values
  ) +
  labs(
    title = "Average Silhouette Width",
    x = NULL,
    y = NULL
  ) +
  common_theme

plot_calinski <- ggplot(
  plot_data,
  aes(
    x = K,
    y = Calinski_Harabasz_Index
  )
) +
  geom_line(
    color = "black",
    linewidth = 0.7
  ) +
  geom_point(
    color = "black",
    size = 2.5
  ) +
  scale_x_continuous(
    breaks = k_values
  ) +
  labs(
    title = "Calinski-Harabasz Index",
    x = NULL,
    y = NULL
  ) +
  common_theme

plot_davies <- ggplot(
  plot_data,
  aes(
    x = K,
    y = Davies_Bouldin_Index
  )
) +
  geom_line(
    color = "black",
    linewidth = 0.7
  ) +
  geom_point(
    color = "black",
    size = 2.5
  ) +
  scale_x_continuous(
    breaks = k_values
  ) +
  labs(
    title = "Davies-Bouldin Index",
    x = NULL,
    y = NULL
  ) +
  common_theme

combined_figure <- (
  (plot_wcss | plot_silhouette) /
    (plot_calinski | plot_davies)
) +
  plot_annotation(
    tag_levels = "A"
  ) &
  theme(
    plot.tag = element_text(
      face = "bold",
      size = 17
    ),
    plot.tag.position = c(0, 0.98)
  )

ggsave(
  filename = "figures/Figure_2.svg",
  plot = combined_figure,
  width = 12,
  height = 5,
  units = "in",
  device = svglite,
  bg = "white"
)

png(
  filename = "figures/Figure_2.png",
  width = 1800,
  height = 1200,
  res = 300
)

print(combined_figure)

dev.off()

write.csv(
  clustering_evaluation_table,
  "results/table_10_clustering_evaluation.csv",
  row.names = FALSE
)

write.csv(
  cluster_stability_table,
  "results/table_11_cluster_stability.csv",
  row.names = FALSE
)

print(combined_figure)
