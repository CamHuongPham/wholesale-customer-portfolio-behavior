library(dplyr)
library(ggplot2)
library(patchwork)

customer_frequency_diversity <- data_clean %>%
  group_by(`Customer ID`) %>%
  summarise(
    Frequency = n_distinct(Invoice),
    Diversity = n_distinct(Product_Category),
    .groups = "drop"
  )

customer_entropy <- data_clean %>%
  filter(!is.na(Product_Category)) %>%
  count(`Customer ID`, Product_Category, name = "PurchaseCount") %>%
  group_by(`Customer ID`) %>%
  mutate(Probability = PurchaseCount / sum(PurchaseCount)) %>%
  summarise(
    Entropy = -sum(Probability * log2(Probability)),
    .groups = "drop"
  )

customer_metrics <- customer_frequency_diversity %>%
  inner_join(customer_entropy, by = "Customer ID")

behavioral_indicator_summary <- data.frame(
  `Behavioral indicator` = c(
    "Purchase frequency",
    "Product category diversity",
    "Behavioral entropy"
  ),
  N = rep(
    format(nrow(customer_metrics), big.mark = ",", scientific = FALSE),
    3
  ),
  Mean = c(
    mean(customer_metrics$Frequency),
    mean(customer_metrics$Diversity),
    mean(customer_metrics$Entropy)
  ),
  Median = c(
    median(customer_metrics$Frequency),
    median(customer_metrics$Diversity),
    median(customer_metrics$Entropy)
  ),
  SD = c(
    sd(customer_metrics$Frequency),
    sd(customer_metrics$Diversity),
    sd(customer_metrics$Entropy)
  ),
  Minimum = c(
    min(customer_metrics$Frequency),
    min(customer_metrics$Diversity),
    min(customer_metrics$Entropy)
  ),
  Q1 = c(
    quantile(customer_metrics$Frequency, 0.25),
    quantile(customer_metrics$Diversity, 0.25),
    quantile(customer_metrics$Entropy, 0.25)
  ),
  Q3 = c(
    quantile(customer_metrics$Frequency, 0.75),
    quantile(customer_metrics$Diversity, 0.75),
    quantile(customer_metrics$Entropy, 0.75)
  ),
  Maximum = c(
    max(customer_metrics$Frequency),
    max(customer_metrics$Diversity),
    max(customer_metrics$Entropy)
  ),
  check.names = FALSE
)

behavioral_indicator_summary[, 3:9] <- round(
  behavioral_indicator_summary[, 3:9],
  2
)

cat("\nTable 5. Descriptive statistics of behavioral indicators\n")
print(behavioral_indicator_summary, row.names = FALSE)

write.csv(
  behavioral_indicator_summary,
  "results/table_5_behavioral_indicator_descriptive_statistics.csv",
  row.names = FALSE
)

plot_distribution <- function(data, variable, x_label, tag,
                              bins = 15, binwidth = NULL,
                              boundary = NULL, breaks = NULL) {

  p <- ggplot(data, aes(x = {{ variable }})) +
    geom_histogram(
      bins = bins,
      binwidth = binwidth,
      boundary = boundary,
      fill = "#555555",
      color = "white",
      linewidth = 0.5
    ) +
    labs(
      x = x_label,
      y = "Number of customers",
      tag = tag
    ) +
    theme_classic(base_size = 24) +
    theme(
      axis.title.x = element_text(
        family = "sans",
        size = 23,
        color = "black",
        margin = margin(t = 12)
      ),
      axis.title.y = element_text(
        family = "sans",
        size = 23,
        color = "black"
      ),
      axis.text.x = element_text(
        family = "sans",
        size = 21,
        color = "black"
      ),
      axis.text.y = element_text(
        family = "sans",
        size = 21,
        color = "black"
      ),
      axis.line = element_line(linewidth = 1.5),
      axis.ticks = element_line(linewidth = 0.8),
      plot.tag = element_text(
        family = "sans",
        size = 32,
        face = "bold"
      ),
      plot.tag.position = c(0, 1),
      plot.margin = margin(15, 8, 10, 8)
    )

  if (!is.null(breaks)) {
    p <- p + scale_x_continuous(breaks = breaks)
  }

  p
}

plot_frequency <- plot_distribution(
  customer_metrics,
  log1p(Frequency),
  "Purchase frequency",
  "A",
  breaks = seq(
    0,
    ceiling(max(log1p(customer_metrics$Frequency), na.rm = TRUE)),
    by = 1
  )
)

plot_diversity <- plot_distribution(
  customer_metrics,
  Diversity,
  "Product category diversity",
  "B",
  binwidth = 1,
  boundary = 0.5,
  breaks = seq(
    floor(min(customer_metrics$Diversity, na.rm = TRUE)),
    ceiling(max(customer_metrics$Diversity, na.rm = TRUE)),
    by = 1
  )
) +
  labs(y = NULL)

plot_entropy <- plot_distribution(
  customer_metrics,
  Entropy,
  "Behavioral entropy",
  "C",
  breaks = seq(
    floor(min(customer_metrics$Entropy, na.rm = TRUE)),
    ceiling(max(customer_metrics$Entropy, na.rm = TRUE)),
    by = 1
  )
) +
  labs(y = NULL)

behavioral_indicator_distributions <- (
  plot_frequency | plot_diversity | plot_entropy
) +
  plot_layout(ncol = 3)

behavioral_indicator_distributions

ggsave(
  filename = "figures/Figure_1.svg",
  plot = behavioral_indicator_distributions,
  width = 20,
  height = 7,
  units = "in",
  device = svglite::svglite,
  bg = "white"
)

png(
  filename = "figures/Figure_1.png",
  width = 1800,
  height = 1200,
  res = 300
)

print(behavioral_indicator_distributions)

dev.off()
