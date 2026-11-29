# AI Assistance Declaration:
# ChatGPT (GPT-6, OpenAI) was used on November 29, 2026 for project planning
# and documentation support. Prompts and AI-use notes are in
# AI_Prompts_Appendix.md. The student must run and verify this script,
# independently check calculations, and take responsibility for the final work.
#
# Synthetic Retail Sales Analysis
# This script generates and analyzes synthetic data only.

# 1. Package setup ---------------------------------------------------------
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Package 'ggplot2' is required. Install it with install.packages('ggplot2').")
}
library(ggplot2)

# 2. Generate reproducible synthetic data ---------------------------------
set.seed(400)

number_of_transactions <- 120

sales_data <- data.frame(
  transaction_id = seq_len(number_of_transactions),
  region = sample(c("North", "South", "East", "West"),
                  number_of_transactions, replace = TRUE),
  category = sample(c("Technology", "Furniture", "Office Supplies"),
                    number_of_transactions, replace = TRUE),
  quantity = sample(1:8, number_of_transactions, replace = TRUE),
  unit_price = round(runif(number_of_transactions, min = 5, max = 250), 2)
)

# 3. Prepare and validate data ---------------------------------------------
sales_data$revenue <- round(sales_data$quantity * sales_data$unit_price, 2)

# Basic validation checks. These stop the script if unexpected data issues occur.
stopifnot(
  nrow(sales_data) == number_of_transactions,
  all(sales_data$quantity > 0),
  all(sales_data$unit_price > 0),
  all(!is.na(sales_data))
)

# 4. Create summary tables -------------------------------------------------
region_summary <- aggregate(
  revenue ~ region,
  data = sales_data,
  FUN = sum
)
region_summary <- region_summary[order(-region_summary$revenue), ]

category_summary <- aggregate(
  revenue ~ category,
  data = sales_data,
  FUN = sum
)
category_summary <- category_summary[order(-category_summary$revenue), ]

# 5. Create output folder and export files --------------------------------
if (!dir.exists("output")) {
  dir.create("output")
}

write.csv(sales_data, "output/synthetic_sales_data.csv", row.names = FALSE)
write.csv(region_summary, "output/sales_by_region.csv", row.names = FALSE)
write.csv(category_summary, "output/sales_by_category.csv", row.names = FALSE)

# 6. Visualize sales by category ------------------------------------------
sales_plot <- ggplot(category_summary,
                     aes(x = reorder(category, revenue), y = revenue)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Synthetic Sales Revenue by Product Category",
    x = "Product category",
    y = "Total revenue"
  ) +
  theme_minimal()

ggsave(
  filename = "output/sales_by_category.png",
  plot = sales_plot,
  width = 8,
  height = 5,
  dpi = 300
)

# 7. Display results in the R console -------------------------------------
print(head(sales_data))
print(region_summary)
print(category_summary)
print(sales_plot)

message("Analysis complete. Review the files saved in the output/ folder.")
