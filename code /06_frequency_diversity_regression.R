library(dplyr)

analysis_data <- customer_metrics %>%
  mutate(
    .original_row = row_number(),
    Frequency = as.numeric(Frequency),
    Diversity = as.numeric(Diversity)
  ) %>%
  filter(
    is.finite(Frequency),
    is.finite(Diversity),
    Frequency >= 0,
    Diversity >= 0
  ) %>%
  mutate(log_Frequency = log1p(Frequency))

if (nrow(analysis_data) < 10) {
  stop("Insufficient valid observations for regression.")
}

model_linear <- lm(
  Diversity ~ log_Frequency,
  data = analysis_data
)

model_quadratic <- lm(
  Diversity ~ log_Frequency + I(log_Frequency^2),
  data = analysis_data
)

model_comparison <- anova(model_linear, model_quadratic)

p_nonlinearity <- model_comparison$`Pr(>F)`[2]

aic_linear <- AIC(model_linear)
aic_quadratic <- AIC(model_quadratic)

selected_model_name <- if (
  is.finite(p_nonlinearity) &&
    p_nonlinearity < 0.05 &&
    aic_quadratic < aic_linear
) "Quadratic" else "Linear"

selected_model <- if (selected_model_name == "Quadratic") {
  model_quadratic
} else {
  model_linear
}

model_summary <- summary(selected_model)

analysis_data <- analysis_data %>%
  mutate(
    Diversity_predicted = predict(selected_model),
    Diversity_residual = residuals(selected_model)
  )

customer_metrics$log_Frequency <- NA_real_
customer_metrics$Diversity_predicted <- NA_real_
customer_metrics$Diversity_residual <- NA_real_

idx <- analysis_data$.original_row

customer_metrics$log_Frequency[idx] <- analysis_data$log_Frequency
customer_metrics$Diversity_predicted[idx] <- analysis_data$Diversity_predicted
customer_metrics$Diversity_residual[idx] <- analysis_data$Diversity_residual

coefficients_table <- coef(model_summary)

beta_0 <- coefficients_table["(Intercept)", "Estimate"]
beta_1 <- coefficients_table["log_Frequency", "Estimate"]

beta_2 <- if (selected_model_name == "Quadratic") {
  coefficients_table["I(log_Frequency^2)", "Estimate"]
} else {
  NA_real_
}

model_r_squared <- model_summary$r.squared
residual_sd <- model_summary$sigma

model_comparison_results <- data.frame(
  Statistic = c(
    "Linear model AIC",
    "Quadratic model AIC",
    "Nested-model F-test",
    "Selected model"
  ),
  Result = c(
    format(round(aic_linear), big.mark = ",", scientific = FALSE),
    format(round(aic_quadratic), big.mark = ",", scientific = FALSE),
    if (p_nonlinearity < 0.001) {
      "p < 0.001"
    } else {
      paste0("p = ", sprintf("%.3f", p_nonlinearity))
    },
    selected_model_name
  ),
  stringsAsFactors = FALSE
)

quadratic_model_estimation <- data.frame(
  Statistic = c(
    "Number of observations (N)",
    "Intercept (β₀)",
    "Linear term coefficient (β₁)",
    "Quadratic term coefficient (β₂)",
    "Model R²",
    "Residual standard deviation (SD)"
  ),
  Result = c(
    format(nrow(analysis_data), big.mark = ",", scientific = FALSE),
    sprintf("%.3f", beta_0),
    sprintf("%.3f", beta_1),
    if (is.finite(beta_2)) sprintf("%.3f", beta_2) else "Not included",
    sprintf("%.3f", model_r_squared),
    sprintf("%.3f", residual_sd)
  ),
  stringsAsFactors = FALSE
)

model_comparison_and_estimation <- bind_rows(
  data.frame(
    Statistic = "Model comparison",
    Result = "",
    stringsAsFactors = FALSE
  ),
  model_comparison_results,
  data.frame(
    Statistic = "Selected model estimation",
    Result = "",
    stringsAsFactors = FALSE
  ),
  quadratic_model_estimation
)

cat("\nTable 8. Model comparison and estimation results for the selected regression model\n\n")

print(model_comparison_and_estimation, row.names = FALSE, right = FALSE)

write.csv(
  model_comparison_and_estimation,
  "results/table_8_frequency_diversity_regression.csv",
  row.names = FALSE
)
