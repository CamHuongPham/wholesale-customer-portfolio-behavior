install.packages(c("readxl", "dplyr", "tibble", "here"))

library(readxl)
library(dplyr)
library(tibble)
library(here)

retail <- bind_rows(
  read_excel(
    here("data", "online_retail_II.xlsx"),
    sheet = "Year 2009-2010"
  ),
  read_excel(
    here("data", "online_retail_II.xlsx"),
    sheet = "Year 2010-2011"
  )
)

dim(retail)
View(retail)

data_clean <- retail %>%
  filter(
    !is.na(`Customer ID`),
    Quantity > 0
  )

non_merch_codes <- c(
  "POST", "M", "BANK CHARGES", "ADJUST",
  "DOT", "TEST001", "D", "ADJUST2",
  "TEST002", "PADS", "C2", "S",
  "AMAZONFEE", "CRUK", "B", "23444",
  "23574", "23702"
)

data_clean <- data_clean %>%
  filter(!StockCode %in% non_merch_codes)

non_merch_summary <- retail %>%
  filter(
    StockCode %in% non_merch_codes,
    !is.na(StockCode)
  ) %>%
  group_by(StockCode) %>%
  summarise(
    Description = first(na.omit(Description)),
    .groups = "drop"
  ) %>%
  arrange(match(StockCode, non_merch_codes))

print(non_merch_summary, n = Inf)

variable_descriptions <- c(
  Invoice = "Invoice number used to identify each transaction invoice",
  StockCode = "Product identification code",
  Description = "Product description",
  Quantity = "Number of product units recorded in each purchase line",
  InvoiceDate = "Date and time of the transaction",
  Price = "Unit selling price, expressed in British pounds (GBP)",
  `Customer ID` = "Customer identification code",
  Country = "Customer's country"
)

variable_table <- tibble(
  Variable = names(retail),
  Description = unname(variable_descriptions[names(retail)])
)

cat("\nTable 1. Description of variables in the Online Retail II dataset\n")
print(variable_table, n = Inf, width = Inf)

get_duplicate_groups <- function(data) {
  data %>%
    group_by(across(everything())) %>%
    summarise(
      Group_Size = n(),
      .groups = "drop"
    ) %>%
    filter(Group_Size > 1) %>%
    arrange(desc(Group_Size))
}

duplicate_raw_groups <- get_duplicate_groups(retail)
duplicate_clean_groups <- get_duplicate_groups(data_clean)

transaction_data <- data_clean %>%
  mutate(Transaction_Value = Quantity * Price)

get_stats <- function(x) {
  x <- x[!is.na(x) & is.finite(x)]

  c(
    Q1 = unname(quantile(x, 0.25)),
    Median = median(x),
    Q3 = unname(quantile(x, 0.75)),
    `99th percentile` = unname(quantile(x, 0.99)),
    Maximum = max(x)
  )
}

quantity_stats <- get_stats(transaction_data$Quantity)
value_stats <- get_stats(transaction_data$Transaction_Value)

descriptive_statistics <- tibble(
  Variable = c(
    "Product quantity",
    "Transaction value"
  ),
  Q1 = c(
    quantity_stats["Q1"],
    value_stats["Q1"]
  ),
  Median = c(
    quantity_stats["Median"],
    value_stats["Median"]
  ),
  Q3 = c(
    quantity_stats["Q3"],
    value_stats["Q3"]
  ),
  `99th percentile` = c(
    quantity_stats["99th percentile"],
    value_stats["99th percentile"]
  ),
  Maximum = c(
    quantity_stats["Maximum"],
    value_stats["Maximum"]
  )
) %>%
  mutate(across(-Variable, ~ round(as.numeric(.x), 2)))

data_cleaning_summary <- tibble(
  Metric = c(
    "Raw transaction lines",
    "Clean transaction lines",
    "Unique invoices",
    "Unique customers",
    "Unique products",
    "Missing customer IDs remaining",
    "Non-positive quantities remaining",
    "Cancellation lines remaining",
    "Non-positive prices remaining",
    "Non-merchandise code lines remaining",
    "Exact duplicate rows remaining",
    "Exact duplicate groups remaining",
    "Rows in duplicate groups remaining",
    "Maximum quantity in clean data"
  ),
  Value = c(
    nrow(retail),
    nrow(data_clean),
    n_distinct(data_clean$Invoice),
    n_distinct(data_clean$`Customer ID`),
    n_distinct(data_clean$StockCode),
    sum(is.na(data_clean$`Customer ID`)),
    sum(data_clean$Quantity <= 0, na.rm = TRUE),
    sum(grepl("^C", data_clean$Invoice), na.rm = TRUE),
    sum(data_clean$Price <= 0, na.rm = TRUE),
    sum(data_clean$StockCode %in% non_merch_codes, na.rm = TRUE),
    sum(duplicated(data_clean)),
    nrow(duplicate_clean_groups),
    sum(duplicate_clean_groups$Group_Size),
    max(transaction_data$Quantity, na.rm = TRUE)
  )
)

dataset_overview <- tibble(
  Metric = c(
    "Number of transaction lines",
    "Number of unique invoices",
    "Number of unique customers",
    "Number of unique products"
  ),
  Value = c(
    nrow(data_clean),
    n_distinct(data_clean$Invoice),
    n_distinct(data_clean$`Customer ID`),
    n_distinct(data_clean$StockCode)
  )
)

cat("\nData cleaning summary\n")
print(data_cleaning_summary, n = Inf)

cat("\nTable 2. Descriptive statistics of product quantity and transaction value per transaction line\n")
print(descriptive_statistics, n = Inf)

cat("\nTable 3. Overview of the preprocessed dataset\n")
print(dataset_overview, n = Inf)

cancellation_invoices <- retail %>%
  mutate(Invoice = as.character(Invoice)) %>%
  filter(grepl("^C", Invoice)) %>%
  distinct(Invoice) %>%
  mutate(Original_Invoice = sub("^C", "", Invoice))

original_invoices <- retail %>%
  mutate(Invoice = as.character(Invoice)) %>%
  filter(!grepl("^C", Invoice)) %>%
  distinct(Invoice) %>%
  rename(Original_Invoice = Invoice)

cancellation_matching <- cancellation_invoices %>%
  left_join(
    original_invoices %>%
      mutate(Match = TRUE),
    by = "Original_Invoice"
  ) %>%
  mutate(
    Result = ifelse(
      is.na(Match),
      "No matching original invoice",
      "Matching invoice found"
    ),
    Purchase_Invoice = ifelse(
      is.na(Match),
      NA_character_,
      Original_Invoice
    )
  ) %>%
  select(
    Purchase_Invoice,
    Cancellation_Invoice = Invoice,
    Result
  )

cat("\nCancellation and original invoice matching results\n")

if (any(cancellation_matching$Result == "Matching invoice found")) {
  cat("Matching original and cancellation invoice pairs were found.\n")
  cat(
    "Number of matched pairs:",
    sum(cancellation_matching$Result == "Matching invoice found"),
    "\n"
  )
} else {
  cat("No matching original and cancellation invoice pairs were found.\n")
}

write.csv(
  variable_table,
  here("results", "variable_table.csv"),
  row.names = FALSE
)

write.csv(
  non_merch_summary,
  here("results", "non_merch_summary.csv"),
  row.names = FALSE
)

write.csv(
  descriptive_statistics,
  here("results", "descriptive_statistics.csv"),
  row.names = FALSE
)

write.csv(
  data_cleaning_summary,
  here("results", "data_cleaning_summary.csv"),
  row.names = FALSE
)

write.csv(
  dataset_overview,
  here("results", "dataset_overview.csv"),
  row.names = FALSE
)

write.csv(
  cancellation_matching,
  here("results", "cancellation_matching.csv"),
  row.names = FALSE
)
