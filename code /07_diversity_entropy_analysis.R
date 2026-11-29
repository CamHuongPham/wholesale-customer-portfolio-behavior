library(dplyr)

within_diversity_summary <- customer_metrics %>%
  filter(
    !is.na(Diversity),
    !is.na(Entropy),
    is.finite(Diversity),
    is.finite(Entropy)
  ) %>%
  group_by(Diversity) %>%
  summarise(
    n = n(),
    entropy_range = max(Entropy) - min(Entropy),
    .groups = "drop"
  )

repeated_diversity_levels <- within_diversity_summary %>%
  filter(n >= 2)

varying_entropy_levels <- repeated_diversity_levels %>%
  filter(entropy_range > 0)

n_repeated_diversity_levels <- nrow(repeated_diversity_levels)

n_varying_entropy_levels <- nrow(varying_entropy_levels)

valid_diversity_entropy <- customer_metrics %>%
  filter(
    !is.na(Diversity),
    !is.na(Entropy),
    is.finite(Diversity),
    is.finite(Entropy)
  )

n_valid_diversity_entropy <- nrow(valid_diversity_entropy)

customers_in_varying_levels <- valid_diversity_entropy %>%
  filter(Diversity %in% varying_entropy_levels$Diversity) %>%
  nrow()

pielou_valid <- customer_metrics %>%
  filter(
    !is.na(Diversity),
    !is.na(Entropy),
    is.finite(Diversity),
    is.finite(Entropy),
    Diversity > 1
  ) %>%
  mutate(
    Pielou_J = Entropy / log2(Diversity)
  ) %>%
  filter(is.finite(Pielou_J))

pielou_summary <- pielou_valid %>%
  summarise(
    N = n(),
    Median = median(Pielou_J),
    Mean = mean(Pielou_J)
  )

entropy_data <- customer_metrics %>%
  filter(
    !is.na(Diversity),
    !is.na(Entropy),
    is.finite(Diversity),
    is.finite(Entropy)
  ) %>%
  mutate(
    Diversity_factor = factor(Diversity)
  )

model_D <- lm(
  Entropy ~ Diversity_factor,
  data = entropy_data
)

R2_D <- summary(model_D)$r.squared

prop_between_D <- R2_D
prop_within_D <- 1 - R2_D

within_diversity_residual_SD <- sd(residuals(model_D))

fmt_num <- function(x, digits = 3) {
  if (length(x) == 0 || is.na(x) || !is.finite(x)) {
    return("NA")
  }

  sprintf(paste0("%.", digits, "f"), x)
}

fmt_pct <- function(x) {
  paste0(fmt_num(x, 2), "%")
}

diversity_entropy_variation <- data.frame(
  Statistic = c(
    "Diversity levels with ≥ 2 customers",
    "Levels with varying entropy, n (%)",
    "Customers in varying levels, n (%)"
  ),
  Result = c(
    as.character(n_repeated_diversity_levels),
    paste0(
      n_varying_entropy_levels, " (",
      fmt_num(
        if (n_repeated_diversity_levels > 0) {
          100 * n_varying_entropy_levels / n_repeated_diversity_levels
        } else {
          NA_real_
        },
        2
      ),
      "%)"
    ),
    paste0(
      customers_in_varying_levels, " (",
      fmt_num(
        if (n_valid_diversity_entropy > 0) {
          100 * customers_in_varying_levels / n_valid_diversity_entropy
        } else {
          NA_real_
        },
        2
      ),
      "%)"
    )
  ),
  stringsAsFactors = FALSE
)

entropy_variance_decomposition <- data.frame(
  Statistic = c(
    "Number of customers (N)",
    "Diversity levels",
    "Between-diversity variance (%)",
    "Within-diversity variance (%)",
    "Within-diversity residual SD"
  ),
  Result = c(
    format(nrow(entropy_data), big.mark = ",", scientific = FALSE),
    as.character(
      nlevels(droplevels(entropy_data$Diversity_factor))
    ),
    fmt_pct(100 * prop_between_D),
    fmt_pct(100 * prop_within_D),
    fmt_num(within_diversity_residual_SD, 3)
  ),
  stringsAsFactors = FALSE
)

pielou_evenness_summary <- data.frame(
  Statistic = c(
    "Number of customers (N)",
    "Median",
    "Mean"
  ),
  Result = c(
    format(pielou_summary$N, big.mark = ",", scientific = FALSE),
    fmt_num(pielou_summary$Median),
    fmt_num(pielou_summary$Mean)
  ),
  stringsAsFactors = FALSE
)

supplementary_analysis_summary <- bind_rows(
  data.frame(
    Statistic = "Within-diversity entropy variation",
    Result = "",
    stringsAsFactors = FALSE
  ),
  diversity_entropy_variation,
  data.frame(
    Statistic = "Entropy variance decomposition",
    Result = "",
    stringsAsFactors = FALSE
  ),
  entropy_variance_decomposition,
  data.frame(
    Statistic = "Pielou's evenness index",
    Result = "",
    stringsAsFactors = FALSE
  ),
  pielou_evenness_summary
)

cat("\nTable 9. Summary of supplementary analyses of product category diversity, behavioral entropy, and Pielou’s evenness index\n\n")

print(
  supplementary_analysis_summary,
  row.names = FALSE,
  right = FALSE
)

write.csv(
  supplementary_analysis_summary,
  "results/table_9_diversity_entropy_analysis.csv",
  row.names = FALSE
)
