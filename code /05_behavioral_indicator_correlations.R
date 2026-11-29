library(dplyr)
library(tibble)

behavioral_indicators <- customer_metrics %>%
  select(Frequency, Diversity, Entropy)

pearson_correlation_matrix <- cor(
  behavioral_indicators,
  method = "pearson",
  use = "complete.obs"
)

spearman_correlation_matrix <- cor(
  behavioral_indicators,
  method = "spearman",
  use = "complete.obs"
)

behavioral_indicator_correlations <- tibble(
  `Indicator pair` = c(
    "Purchase frequency – Behavioral entropy",
    "Purchase frequency – Product category diversity",
    "Product category diversity – Behavioral entropy"
  ),
  `Pearson (r)` = c(
    pearson_correlation_matrix["Frequency", "Entropy"],
    pearson_correlation_matrix["Frequency", "Diversity"],
    pearson_correlation_matrix["Diversity", "Entropy"]
  ),
  `Spearman (ρ)` = c(
    spearman_correlation_matrix["Frequency", "Entropy"],
    spearman_correlation_matrix["Frequency", "Diversity"],
    spearman_correlation_matrix["Diversity", "Entropy"]
  )
) %>%
  mutate(
    across(
      c(`Pearson (r)`, `Spearman (ρ)`),
      ~ round(.x, 3)
    )
  )

cat("\nTable 7. Pearson and Spearman correlation coefficients between behavioral indicators\n")

print(behavioral_indicator_correlations, n = Inf)

write.csv(
  behavioral_indicator_correlations,
  "results/table_7_behavioral_indicator_correlations.csv",
  row.names = FALSE
)

