# Code

This folder contains the R scripts used to reproduce the empirical analysis of wholesale customer portfolio behavior.

## Workflow

The analysis pipeline should be executed sequentially:

1. `01_data_preprocessing.R`  
   Merge transaction data from both periods and remove invalid purchase records.

2. `02_product_category_classification.R`  
   Classify products into product categories and prepare the categorized transaction data.

3. `03_customer_behavioral_indicators.R`  
   Construct customer-level behavioral indicators (purchase frequency, product category diversity, and behavioral entropy) and generate descriptive statistics and distribution plots.

4. `04_frequency_distribution_NBD.R`  
   Assess the goodness of fit of the zero-truncated Negative Binomial Distribution (NBD) to customer purchase frequency.

5. `05_behavioral_indicator_correlations.R`  
   Examine correlations among the customer behavioral indicators.

6. `06_frequency_diversity_analysis.R`  
   Analyze the relationship between purchase frequency and product category diversity using regression models.

7. `07_diversity_entropy_analysis.R`  
   Examine the relationship between product category diversity and behavioral entropy, including within-diversity entropy variation and Pielou’s evenness.

8. `08_kmeans_clustering_evaluation.R`  
   Evaluate K-means clustering solutions across different numbers of clusters and assess cluster stability.

9. `09_kmeans_cluster_characteristics.R`  
   Perform K-means clustering with four clusters and summarize customer cluster sizes and behavioral characteristics.

10. `10_long_tail_revenue_share_analysis.R`  
    Analyze the long-tail revenue share across customer clusters and examine its relationships with customer behavioral indicators.

11. `11_frequency_restricted_clustering_sensitivity_analysis.R`  
    Assess clustering sensitivity to minimum purchase frequency thresholds.

12. `12_scaling_method_sensitivity_analysis.R`  
    Assess clustering sensitivity to alternative scaling methods.

13. `13_kmeans_pam_sensitivity_analysis.R`  
    Compare K-means and Partitioning Around Medoids (PAM) clustering solutions to assess the robustness of customer segmentation.

## Reproducibility

To run the complete analysis pipeline, execute:

```r
source("code/run_all.R")
```

## Running individual scripts

Each script can also be executed separately when inspecting specific analytical steps.  
Run the scripts in sequential order to ensure that required objects generated in previous steps are available.

Example:

```r
source("code/01_data_preprocessing.R")
source("code/02_product_category_classification.R")
source("code/09_kmeans_cluster_characteristics.R")
```

## Required packages

Install the required R packages before running the analysis:

```r
install.packages(c(
  "readxl",
  "dplyr",
  "here",
  "ggplot2",
  "tibble",
  "tidyr",
  "svglite"
))
```
