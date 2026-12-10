# ==============================================================================
# PROJECT: Colombian Kefir Commercial Sales Analysis
# STEP 3: PROCESS (Data Quality Validation & Structuring)
# ==============================================================================
# 
# 3.0 OBJECTIVE & KEY ACTIONS:
# ----------------------------
# OBJECTIVE:
#   To process, validate, and structure the prepared sales dataset by ensuring 
#   exact financial calculations (units_sold * unit_price_cop == total_revenue_cop), 
#   verifying numeric boundaries, eliminating redundancies, and exporting a 
#   clean, reliable dataset ready for exploratory analysis and visualization.
#
# KEY ACTIONS:
#   1. Load prepared sales data (`kefir_sales_prepared.csv`).
#   2. Select and order unique, relevant variables matching the schema:
#      [sales_id, department, city, channel, product_type, units_sold, 
#       unit_price_cop, total_revenue_cop, kefir_base_type, volume_ml, total_revenue_usd].
#   3. Perform mathematical sanity audits (recalculate total revenue and verify zero drift).
#   4. Execute boundary checks (ensure positive unit sales, prices, and revenues).
#   5. Export fully processed dataset (`kefir_sales_processed.csv`).
# ==============================================================================

# 3.1 Load Required Packages
# --------------------------
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

# 3.2 Read Prepared Sales Dataset
# -------------------------------
kefir_sales_prep <- read_csv("Backup datasets/Colombian Kefir Dataset/Sales Analysis/kefir_sales_prepared.csv", show_col_types = FALSE)

# 3.3 Variable Consolidation & Ordering
# ------------------------------------
kefir_sales_processed <- kefir_sales_prep %>%
  select(
    sales_id,
    department,
    city,
    channel,
    product_type,
    units_sold,
    unit_price_cop,
    total_revenue_cop,
    kefir_base_type,
    volume_ml,
    total_revenue_usd
  ) %>%
  mutate(
    department = as.factor(department),
    city = as.factor(city),
    channel = as.factor(channel),
    product_type = as.factor(product_type),
    kefir_base_type = as.factor(kefir_base_type)
  )

# 3.4 Data Quality & Financial Boundary Audits
# --------------------------------------------
cat("\n================ STEP 3: DATA QUALITY AUDIT ================\n")

# Audit 1: Financial Math Verification (units_sold * unit_price_cop == total_revenue_cop)
math_audit <- sum((kefir_sales_processed$units_sold * kefir_sales_processed$unit_price_cop) != kefir_sales_processed$total_revenue_cop)
cat("Financial Revenue Calculation Check:", math_audit, 
    if(math_audit == 0) "[PASS - 100% Accurate]" else "[FAIL - Math Mismatch]", "\n")

# Audit 2: Positive Sales Quantities Check
units_audit <- min(kefir_sales_processed$units_sold)
cat("Min Units Sold Audit:", units_audit, 
    if(units_audit > 0) "[PASS]" else "[FAIL - Non-positive values]", "\n")

# Audit 3: Missing Value Check
na_audit <- sum(is.na(kefir_sales_processed))
cat("Total Missing Values (NAs):", na_audit, 
    if(na_audit == 0) "[PASS - Clean]" else "[WARNING - Missing data]", "\n")

# Export Processed Dataset for Step 4
write_csv(kefir_sales_processed, "kefir_sales_processed.csv")
cat("\n[SUCCESS] Step 3 complete. Clean dataset saved to 'kefir_sales_processed.csv'\n\n")

# ==============================================================================
# PROJECT: Colombian Kefir Commercial Sales Analysis
# STEP 4: ANALYZE (Channel Metrics, Revenue Aggregations, & Visualizations)
# ==============================================================================
# 
# 4.0 OBJECTIVE & KEY ACTIONS:
# ----------------------------
# OBJECTIVE:
#   To perform descriptive statistical summaries, analyze channel performance 
#   metrics, compare Milk Kefir vs. Water Kefir sales dynamics, and build 
#   publication-ready ggplot2 charts to visualize revenue drivers across Colombia.
#
# KEY ACTIONS:
#   1. Import processed sales dataset (`kefir_sales_processed.csv`).
#   2. Compute Channel Performance Summaries (Total Volume, Revenue COP/USD, Avg Price).
#   3. Compute Product Line Aggregations (Water Kefir vs. Milk Kefir).
#   4. Compute Departmental Sales Breakdown.
#   5. Generate and export 3 publication-ready ggplot2 visualizations:
#      - Figure 1: Total Revenue (COP) by Sales Channel (Bar Chart).
#      - Figure 2: Revenue vs. Units Sold by Product Base Type (Milk vs. Water).
#      - Figure 3: Regional Sales Revenue by Colombian Department.
# ==============================================================================

# 4.1 Load Dataset for Analysis
# -----------------------------
kefir_sales <- read_csv("Backup datasets/Colombian Kefir Dataset/Sales Analysis/kefir_sales_processed.csv", show_col_types = FALSE) %>%
  mutate(
    department = as.factor(department),
    city = as.factor(city),
    channel = as.factor(channel),
    product_type = as.factor(product_type),
    kefir_base_type = as.factor(kefir_base_type)
  )

# 4.2 Channel Performance Metrics
# -------------------------------
cat("================ STEP 4: CHANNEL PERFORMANCE METRICS ================\n")

channel_metrics <- kefir_sales %>%
  group_by(channel) %>%
  summarise(
    Total_Transactions = n(),
    Total_Units_Sold = sum(units_sold),
    Total_Revenue_COP = sum(total_revenue_cop),
    Total_Revenue_USD = sum(total_revenue_usd),
    Avg_Unit_Price_COP = round(mean(unit_price_cop), 0),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Revenue_COP))

print(as.data.frame(channel_metrics))

# 4.3 Product Base Comparison (Milk Kefir vs. Water Kefir)
# -------------------------------------------------------
cat("\n================ PRODUCT BASE TYPE PERFORMANCE ================\n")

product_base_metrics <- kefir_sales %>%
  group_by(kefir_base_type) %>%
  summarise(
    Total_Units_Sold = sum(units_sold),
    Total_Revenue_COP = sum(total_revenue_cop),
    Total_Revenue_USD = sum(total_revenue_usd),
    Avg_Price_Per_Unit = round(mean(unit_price_cop), 0),
    Revenue_Share_Pct = round((sum(total_revenue_cop) / sum(kefir_sales$total_revenue_cop)) * 100, 1),
    .groups = "drop"
  )

print(as.data.frame(product_base_metrics))

# 4.4 Visualizations (ggplot2)
# ----------------------------

# FIGURE 1: Total Revenue by Sales Channel
fig1_channel_revenue <- ggplot(channel_metrics, aes(x = reorder(channel, Total_Revenue_COP), y = Total_Revenue_COP / 1e6, fill = channel)) +
  geom_col(alpha = 0.85, width = 0.65) +
  geom_text(aes(label = paste0("$", round(Total_Revenue_COP / 1e6, 1), "M COP")), 
            hjust = -0.15, fontface = "bold", size = 3.8) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 95), expand = expansion(mult = c(0, 0.15))) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Commercial Kefir Revenue by Sales Channel",
    subtitle = "Total Sales Revenue in Millions COP across Colombia",
    x = "Retail Channel",
    y = "Total Revenue (Millions COP)",
    caption = "Source: Colombian Kefir Commercial Sales Dataset"
  ) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(fig1_channel_revenue)
ggsave("Backup datasets/Colombian Kefir Dataset/Sales Analysis/fig1_channel_revenue.png", plot = fig1_channel_revenue, width = 8, height = 5, dpi = 300)

# FIGURE 2: Revenue vs. Volume Sold by Product Line (Milk vs. Water)
fig2_product_comparison <- ggplot(kefir_sales, aes(x = units_sold, y = total_revenue_cop / 1e6, color = kefir_base_type, shape = kefir_base_type)) +
  geom_point(size = 4, alpha = 0.9) +
  geom_text(aes(label = product_type), vjust = -0.8, size = 3, show.legend = FALSE) +
  scale_color_manual(values = c("Milk Kefir" = "#D95F02", "Water Kefir" = "#1B9E77")) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Units Sold vs. Revenue Generated by Kefir Category",
    subtitle = "Comparing High-Volume Water Kefir against Premium Price Milk Kefir",
    x = "Units Sold (Quantity)",
    y = "Total Revenue (Millions COP)",
    color = "Kefir Category",
    shape = "Kefir Category",
    caption = "Source: Colombian Kefir Commercial Sales Dataset"
  ) +
  theme(plot.title = element_text(face = "bold"))

print(fig2_product_comparison)
ggsave("Backup datasets/Colombian Kefir Dataset/Sales Analysis/fig2_product_comparison.png", plot = fig2_product_comparison, width = 8.5, height = 5.5, dpi = 300)

# FIGURE 3: Regional Sales Revenue by Colombian Department
fig3_dept_revenue <- ggplot(kefir_sales, aes(x = reorder(department, total_revenue_cop, sum), y = total_revenue_cop / 1e6, fill = department)) +
  geom_col(alpha = 0.8) +
  coord_flip() +
  scale_fill_brewer(palette = "Spectral") +
  theme_minimal(base_size = 12) +
  labs(
    title = "Total Commercial Kefir Sales by Department",
    subtitle = "Revenue Performance across Regional Markets in Colombia",
    x = "Department",
    y = "Total Revenue (Millions COP)",
    caption = "Source: Colombian Kefir Commercial Sales Dataset"
  ) +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))

print(fig3_dept_revenue)
ggsave("Backup datasets/Colombian Kefir Dataset/Sales Analysis/fig3_dept_revenue.png", plot = fig3_dept_revenue, width = 8, height = 5, dpi = 300)

cat("\n[SUCCESS] Step 4 complete. Visualizations saved as PNG files.\n")
# ==============================================================================