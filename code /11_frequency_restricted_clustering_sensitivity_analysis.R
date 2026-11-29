library(dplyr)
library(tidyr)

customer_metrics_p1 <- frequency_table %>%
  inner_join(diversity_table, by = "Customer ID") %>%
  inner_join(entropy_table, by = "Customer ID") %>%
  filter(
    is.finite(Frequency),
    is.finite(Diversity),
    is.finite(Entropy)
  )

run_clustering <- function(min_frequency) {

  model_data <- customer_metrics_p1 %>%
    filter(Frequency >= min_frequency) %>%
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
  AIC_linear <- AIC(diversity_model_linear)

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

    if (
      is.finite(F_p_value) &&
      F_p_value < 0.05 &&
      AIC(diversity_model_quadratic) < AIC_linear
    ) {
      diversity_model <- diversity_model_quadratic
    }
  }

  customer_metrics <- model_data %>%
    mutate(
      Diversity_Adjusted = as.numeric(
        residuals(diversity_model)
      ),
      Evenness = if_else(
        Diversity > 1,
        Entropy / log2(Diversity),
        NA_real_
      )
    )

  clustering_data <- customer_metrics %>%
    select(
      `Customer ID`,
      log_Frequency,
      Diversity_Adjusted,
      Evenness
    ) %>%
    filter(
      !is.na(`Customer ID`),
      is.finite(log_Frequency),
      is.finite(Diversity_Adjusted),
      is.finite(Evenness)
    ) %>%
    distinct(`Customer ID`, .keep_all = TRUE)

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

  clustering_data <- clustering_data %>%
    mutate(
      Cluster = factor(
        kmeans_fit$cluster,
        levels = 1:4
      )
    )

  cluster_order <- clustering_data %>%
    group_by(Cluster) %>%
    summarise(
      Mean_Log_Frequency = mean(log_Frequency),
      .groups = "drop"
    ) %>%
    arrange(desc(Mean_Log_Frequency)) %>%
    mutate(
      New_Cluster = paste0("Cluster ", row_number())
    )

  clustering_data <- clustering_data %>%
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

  cluster_summary <- clustering_data %>%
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
      Cluster = as.character(Cluster),
      `Number of customers` = format(
        N,
        big.mark = ",",
        scientific = FALSE,
        trim = TRUE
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

  cluster_membership <- clustering_data %>%
    transmute(
      `Customer ID`,
      Cluster = as.character(Cluster)
    )

  return(
    list(
      summary = cluster_summary,
      membership = cluster_membership
    )
  )
}

result_frequency_2 <- run_clustering(2)
result_frequency_3 <- run_clustering(3)

S1 <- result_frequency_2$summary
S2 <- result_frequency_3$summary

frequency_2_membership <- result_frequency_2$membership
frequency_3_membership <- result_frequency_3$membership

original_model <- cluster_fde_summary
frequency_2_model <- S1
frequency_3_model <- S2

original_membership <- clustering_data %>%
  transmute(
    `Customer ID`,
    Cluster = as.character(Cluster)
  )

get_cluster_ranking <- function(data) {

  data %>%
    mutate(
      Log_Frequency = as.numeric(
        sub(" ±.*", "", `Log-transformed purchase frequency`)
      ),
      Adjusted_Diversity = as.numeric(
        sub(
          " ±.*",
          "",
          `Purchase-frequency-adjusted product category diversity`
        )
      ),
      Evenness = as.numeric(
        sub(" ±.*", "", `Pielou's evenness index`)
      )
    ) %>%
    summarise(
      `Purchase frequency` = paste(
        as.character(Cluster[order(-Log_Frequency)]),
        collapse = " → "
      ),
      `Purchase-frequency-adjusted product category diversity` = paste(
        as.character(Cluster[order(-Adjusted_Diversity)]),
        collapse = " → "
      ),
      `Pielou's evenness` = paste(
        as.character(Cluster[order(-Evenness)]),
        collapse = " → "
      )
    )
}

original_ranking <- get_cluster_ranking(original_model)
frequency_2_ranking <- get_cluster_ranking(frequency_2_model)
frequency_3_ranking <- get_cluster_ranking(frequency_3_model)

table_s1 <- data.frame(
  `Behavioral indicator` = names(original_ranking),
  `Original model` = as.character(
    unlist(original_ranking[1, ])
  ),
  `Frequency ≥ 2` = as.character(
    unlist(frequency_2_ranking[1, ])
  ),
  `Frequency ≥ 3` = as.character(
    unlist(frequency_3_ranking[1, ])
  ),
  check.names = FALSE
)

cat(
  "\nTable S1. Comparison of key behavioral characteristics across the original and frequency-restricted clustering solutions\n\n"
)

print(
  table_s1,
  row.names = FALSE
)

original_n <- sum(as.numeric(gsub(
  ",",
  "",
  original_model$`Number of customers`
)))

create_model_table <- function(data, model_name) {

  cluster_n <- as.numeric(
    gsub(",", "", data$`Number of customers`)
  )

  model_n <- sum(cluster_n)

  header_row <- data.frame(
    Cluster = model_name,
    `Number of customers` = paste0(
      format(
        model_n,
        big.mark = ",",
        scientific = FALSE
      ),
      " (",
      format(
        round(model_n / original_n * 100, 1),
        nsmall = 1
      ),
      "%)"
    ),
    `Log-transformed purchase frequency` = "",
    `Purchase-frequency-adjusted product category diversity` = "",
    `Pielou's evenness index` = "",
    check.names = FALSE
  )

  cluster_rows <- data.frame(
    Cluster = data$Cluster,
    `Number of customers` = paste0(
      data$`Number of customers`,
      " (",
      format(
        round(cluster_n / original_n * 100, 1),
        nsmall = 1
      ),
      "%)"
    ),
    `Log-transformed purchase frequency` = data$`Log-transformed purchase frequency`,
    `Purchase-frequency-adjusted product category diversity` = data$`Purchase-frequency-adjusted product category diversity`,
    `Pielou's evenness index` = data$`Pielou's evenness index`,
    check.names = FALSE
  )

  bind_rows(
    header_row,
    cluster_rows
  )
}

table_s2 <- bind_rows(
  create_model_table(
    S1,
    "Purchase frequency ≥ 2"
  ),
  create_model_table(
    S2,
    "Purchase frequency ≥ 3"
  )
)

cat(
  "\nTable S2. Size and behavioral characteristics of customer clusters in P1 under the purchase frequency ≥ 2 and purchase frequency ≥ 3 restrictions\n\n"
)

print(
  table_s2,
  row.names = FALSE
)

calculate_similarity <- function(original, restricted) {

  comparison_data <- original %>%
    inner_join(
      restricted,
      by = "Customer ID",
      suffix = c("_original", "_restricted")
    )

  original_cluster <- comparison_data$Cluster_original
  restricted_cluster <- comparison_data$Cluster_restricted

  cluster_labels <- paste0("Cluster ", 1:4)

  contingency_table <- table(
    factor(original_cluster, levels = cluster_labels),
    factor(restricted_cluster, levels = cluster_labels)
  )

  choose_2 <- function(x) {
    x * (x - 1) / 2
  }

  n <- sum(contingency_table)
  sum_cells <- sum(choose_2(contingency_table))
  sum_rows <- sum(choose_2(rowSums(contingency_table)))
  sum_columns <- sum(choose_2(colSums(contingency_table)))
  total_pairs <- choose_2(n)

  expected_index <- sum_rows * sum_columns / total_pairs
  maximum_index <- (sum_rows + sum_columns) / 2

  ARI <- if (
    n < 2 || maximum_index == expected_index
  ) {
    NA_real_
  } else {
    (sum_cells - expected_index) /
      (maximum_index - expected_index)
  }

  jaccard_matrix <- matrix(
    NA_real_,
    nrow = 4,
    ncol = 4,
    dimnames = list(
      Original = cluster_labels,
      Restricted = cluster_labels
    )
  )

  for (i in 1:4) {
    for (j in 1:4) {

      set_original <- original_cluster == cluster_labels[i]
      set_restricted <- restricted_cluster == cluster_labels[j]

      intersection <- sum(set_original & set_restricted)
      union <- sum(set_original | set_restricted)

      jaccard_matrix[i, j] <- if (union == 0) {
        NA_real_
      } else {
        intersection / union
      }
    }
  }

  cat("\nJaccard similarity matrix:\n")
  print(round(jaccard_matrix, 3))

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
        ],
        na.rm = TRUE
      )
    }
  )

  best_matching <- permutations[
    which.max(matching_scores),
  ]

  matched_jaccard <- jaccard_matrix[
    cbind(1:4, best_matching)
  ]

  data.frame(
    `Adjusted Rand Index` = round(ARI, 3),
    `Match pair 1` = round(matched_jaccard[1], 3),
    `Match pair 2` = round(matched_jaccard[2], 3),
    `Match pair 3` = round(matched_jaccard[3], 3),
    `Match pair 4` = round(matched_jaccard[4], 3),
    check.names = FALSE
  )
}

similarity_2 <- calculate_similarity(
  original_membership,
  frequency_2_membership
)

similarity_3 <- calculate_similarity(
  original_membership,
  frequency_3_membership
)

table_s3 <- bind_rows(
  data.frame(
    Comparison = "Original vs. Purchase frequency ≥ 2",
    similarity_2,
    check.names = FALSE
  ),
  data.frame(
    Comparison = "Original vs. Purchase frequency ≥ 3",
    similarity_3,
    check.names = FALSE
  )
)

cat(
  "\nTable S3. Similarity of cluster membership between the original and frequency-restricted clustering\n\n"
)

print(
  table_s3,
  row.names = FALSE
)

write.csv(
  table_s1,
  "results/table_s1_cluster_ranking_comparison.csv",
  row.names = FALSE
)

write.csv(
  table_s2,
  "results/table_s2_frequency_restricted_cluster_characteristics.csv",
  row.names = FALSE
)

write.csv(
  table_s3,
  "results/table_s3_cluster_membership_similarity.csv",
  row.names = FALSE
)
