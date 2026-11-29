library(dplyr)
library(cluster)

clustering_data <- fde_cluster_data

clustering_matrix <- clustering_data %>%
  select(
    log_Frequency,
    Diversity_Adjusted,
    Evenness
  ) %>%
  as.matrix()

clustering_scaled <- scale(clustering_matrix)

set.seed(123)

kmeans_fit <- kmeans(
  x = clustering_scaled,
  centers = 4,
  nstart = 50,
  iter.max = 100
)

pam_fit <- cluster::pam(
  x = clustering_scaled,
  k = 4,
  metric = "euclidean",
  stand = FALSE
)

prepare_membership <- function(cluster_labels) {

  model_membership <- clustering_data %>%
    mutate(
      Cluster = factor(
        cluster_labels,
        levels = 1:4
      )
    )

  cluster_order <- model_membership %>%
    group_by(Cluster) %>%
    summarise(
      Mean_Log_Frequency = mean(log_Frequency),
      .groups = "drop"
    ) %>%
    arrange(desc(Mean_Log_Frequency)) %>%
    mutate(
      New_Cluster = paste0("Cluster ", row_number())
    )

  model_membership %>%
    left_join(
      cluster_order %>%
        select(Cluster, New_Cluster),
      by = "Cluster"
    ) %>%
    mutate(
      Cluster = factor(
        New_Cluster,
        levels = paste0("Cluster ", 1:4)
      )
    ) %>%
    select(-New_Cluster)
}

kmeans_membership <- prepare_membership(
  kmeans_fit$cluster
)

pam_membership <- prepare_membership(
  pam_fit$clustering
)

summarise_clusters <- function(data, method_name) {

  data %>%
    group_by(Cluster) %>%
    summarise(
      N = n(),
      Mean_Log_Frequency = mean(log_Frequency),
      SD_Log_Frequency = sd(log_Frequency),
      Mean_Diversity_Adjusted = mean(Diversity_Adjusted),
      SD_Diversity_Adjusted = sd(Diversity_Adjusted),
      Mean_Evenness = mean(Evenness),
      SD_Evenness = sd(Evenness),
      .groups = "drop"
    ) %>%
    transmute(
      Method = method_name,
      Cluster = as.character(Cluster),
      `Number of customers (n%)` = sprintf(
        "%s (%.1f%%)",
        format(
          N,
          big.mark = ",",
          scientific = FALSE,
          trim = TRUE
        ),
        N / nrow(clustering_data) * 100
      ),
      `Log-transformed purchase frequency` = sprintf(
        "%.3f ± %.3f",
        Mean_Log_Frequency,
        SD_Log_Frequency
      ),
      `Purchase-frequency-adjusted product category diversity` = sprintf(
        "%.3f ± %.3f",
        Mean_Diversity_Adjusted,
        SD_Diversity_Adjusted
      ),
      `Pielou's evenness index` = sprintf(
        "%.3f ± %.3f",
        Mean_Evenness,
        SD_Evenness
      )
    )
}

table_s6 <- bind_rows(
  summarise_clusters(
    kmeans_membership,
    "K-means"
  ),
  summarise_clusters(
    pam_membership,
    "PAM"
  )
)

cat("\nTable S6. Comparison of cluster characteristics between K-means and PAM solutions\n")

print(
  as.data.frame(table_s6),
  row.names = FALSE
)

membership_comparison <- kmeans_membership %>%
  select(
    `Customer ID`,
    Cluster_Kmeans = Cluster
  ) %>%
  inner_join(
    pam_membership %>%
      select(
        `Customer ID`,
        Cluster_PAM = Cluster
      ),
    by = "Customer ID"
  )

calculate_ari <- function(cluster_1, cluster_2) {

  contingency_table <- table(
    cluster_1,
    cluster_2
  )

  choose_2 <- function(x) {
    x * (x - 1) / 2
  }

  n <- sum(contingency_table)

  if (n < 2) {
    return(NA_real_)
  }

  sum_cells <- sum(
    choose_2(contingency_table)
  )

  sum_rows <- sum(
    choose_2(rowSums(contingency_table))
  )

  sum_columns <- sum(
    choose_2(colSums(contingency_table))
  )

  total_pairs <- choose_2(n)

  expected_index <- sum_rows * sum_columns / total_pairs
  maximum_index <- 0.5 * (sum_rows + sum_columns)

  denominator <- maximum_index - expected_index

  if (denominator == 0) {
    return(NA_real_)
  }

  (sum_cells - expected_index) / denominator
}

cluster_labels <- paste0(
  "Cluster ",
  1:4
)

jaccard_matrix <- matrix(
  NA_real_,
  nrow = 4,
  ncol = 4,
  dimnames = list(
    K_means = cluster_labels,
    PAM = cluster_labels
  )
)

for (i in 1:4) {
  for (j in 1:4) {

    set_kmeans <- membership_comparison$Cluster_Kmeans == cluster_labels[i]
    set_pam <- membership_comparison$Cluster_PAM == cluster_labels[j]

    intersection <- sum(set_kmeans & set_pam)
    union <- sum(set_kmeans | set_pam)

    if (union > 0) {
      jaccard_matrix[i, j] <- intersection / union
    }
  }
}

cat("\nJaccard similarity matrix\n")

print(
  round(jaccard_matrix, 3)
)

permutations <- as.matrix(
  expand.grid(
    rep(list(1:4), 4)
  )
)

permutations <- permutations[
  apply(
    permutations,
    1,
    function(x) length(unique(x)) == 4
  ),
  ,
  drop = FALSE
]

matching_scores <- apply(
  permutations,
  1,
  function(x) {
    sum(
      jaccard_matrix[
        cbind(1:4, x)
      ]
    )
  }
)

best_matching <- permutations[
  which.max(matching_scores),
]

optimal_matching <- data.frame(
  K_means_Cluster = cluster_labels,
  Matched_PAM_Cluster = cluster_labels[best_matching],
  Jaccard_Similarity = jaccard_matrix[
    cbind(1:4, best_matching)
  ]
)

cat("\nOptimal cluster matching\n")

print(
  optimal_matching %>%
    mutate(
      Jaccard_Similarity = round(
        Jaccard_Similarity,
        3
      )
    ),
  row.names = FALSE
)

table_s7 <- data.frame(
  Comparison = "K-means vs. PAM",
  `Adjusted Rand Index` = calculate_ari(
    membership_comparison$Cluster_Kmeans,
    membership_comparison$Cluster_PAM
  ),
  `Match pair 1` = optimal_matching$Jaccard_Similarity[1],
  `Match pair 2` = optimal_matching$Jaccard_Similarity[2],
  `Match pair 3` = optimal_matching$Jaccard_Similarity[3],
  `Match pair 4` = optimal_matching$Jaccard_Similarity[4],
  check.names = FALSE
) %>%
  mutate(
    across(
      -Comparison,
      ~ round(.x, 3)
    )
  )

cat("\nTable S7. Similarity of cluster membership between K-means and PAM solutions\n")

print(
  as.data.frame(table_s7),
  row.names = FALSE
)

write.csv(
  table_s6,
  "results/table_s6_kmeans_pam_cluster_characteristics.csv",
  row.names = FALSE
)

write.csv(
  optimal_matching,
  "results/table_s7_optimal_kmeans_pam_cluster_matching.csv",
  row.names = FALSE
)

write.csv(
  table_s7,
  "results/table_s8_kmeans_pam_cluster_similarity.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame(jaccard_matrix),
  "results/jaccard_similarity_matrix_kmeans_pam.csv",
  row.names = TRUE
)
