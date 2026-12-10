# ==============================================================================
# PROJECT: Colombian Kefir Commercial Sales Analysis
# STEP 1: ASK & STEP 2: PREPARE (Data Import, Cleaning, & Structuring)
# ==============================================================================
# 
# 1.0 STEP 1: ASK (BUSINESS TASK & HYPOTHESES)
# --------------------------------------------
# Business Task:
#   Analyze commercial sales performance across Colombian departments, retail 
#   channels, and product lines (Water Kefir vs. Milk Kefir) to identify top 
#   revenue drivers, pricing efficiency, and regional market demand.
#
# Key Questions:
#   1. Which department and sales channel generate the highest total revenue?
#   2. How do sales volumes and revenue compare between Milk Kefir and Water Kefir?
#   3. What is the overall sales volume and total revenue across all regions?
#
# 2.0 STEP 2: PREPARE (OBJECTIVE & KEY ACTIONS)
# ---------------------------------------------
# OBJECTIVE:
#   To import, inspect, clean string-formatted numeric columns, and structure 
#   the commercial sales dataset into a clean, tidy R dataframe ready for analysis.
#
# KEY ACTIONS:
#   1. Load required libraries (`tidyverse`, `janitor`).
#   2. Read raw CSV dataset (`Colombian Kefir Commercial Sales Dataset - Sales Analysis.csv`).
#   3. Clean numeric columns (remove `$`, commas, and cast to numeric).
#   4. Convert categorical variables to factors.
#   5. Engineer derived variables (`kefir_base_type`, `volume_ml`, `revenue_usd`).
#   6. Verify data integrity and export `kefir_sales_prepared.csv`.
# ==============================================================================

# 2.1 Load Required Packages
# --------------------------
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("janitor")) install.packages("janitor")

library(tidyverse)
library(janitor)

# 2.2 Import Raw Dataset
# ----------------------
file_path <- "Backup datasets/Colombian Kefir Dataset/Sales Analysis/Colombian Kefir Commercial Sales Dataset - Sales Analysis.csv"

kefir_sales_raw <- read_csv("Backup datasets/Colombian Kefir Dataset/Sales Analysis/Colombian Kefir Commercial Sales Dataset - Sales Analysis.csv", show_col_types = FALSE)

cat("\n--- RAW DATASET OVERVIEW ---\n")
glimpse(kefir_sales_raw)

# 2.3 Data Cleaning & Transformation
# ----------------------------------
kefir_sales_prepared <- kefir_sales_raw %>%
  # Standardize column headers to clean snake_case
  clean_names() %>%
  
  # Strip text symbols and convert formatted strings to numeric
  mutate(
    units_sold = as.numeric(gsub(",", "", units_sold)),
    unit_price_cop = as.numeric(gsub(",", "", unit_price_cop)),
    total_revenue_cop = as.numeric(gsub("[\\$,]", "", total_revenue_cop))
  ) %>%
  
  # Structural Conversions: Encode categorical columns as factors
  mutate(
    sales_id = as.character(sales_id),
    department = as.factor(department),
    city = as.factor(city),
    channel = as.factor(channel),
    product_type = as.factor(product_type)
  ) %>%
  
  # Feature Engineering for Advanced Segmentation
  mutate(
    # Classify product base: Water Kefir vs. Milk Kefir
    kefir_base_type = as.factor(if_else(
      str_detect(as.character(product_type), "Water"), "Water Kefir", "Milk Kefir"
    )),
    
    # Extract package volume in mL (280, 500, 1000)
    volume_ml = as.numeric(str_extract(as.character(product_type), "\\d+")),
    
    # Approximate Revenue in USD (assuming standard exchange rate ~4,000 COP/USD)
    total_revenue_usd = round(total_revenue_cop / 4000, 2)
  )

# 2.4 Data Integrity Checks
# -------------------------
cat("\n================ DATA CLEANING AUDIT ================\n")

# Check 1: Revenue Math Consistency (units_sold * unit_price_cop == total_revenue_cop)
revenue_check <- sum((kefir_sales_prepared$units_sold * kefir_sales_prepared$unit_price_cop) != kefir_sales_prepared$total_revenue_cop)
cat("Revenue Calculation Mismatch Check:", revenue_check, if(revenue_check == 0) "[PASS]" else "[FAIL]", "\n")

# Check 2: Missing Values Check
missing_check <- sum(is.na(kefir_sales_prepared))
cat("Total Missing Values (NAs):", missing_check, if(missing_check == 0) "[PASS]" else "[WARNING]", "\n")

# 2.5 Verification & Summary Output
# ---------------------------------
cat("\n================ PREPARED DATASET STRUCTURE ================\n")
glimpse(kefir_sales_prepared)

cat("\n--- TOTAL SALES SUMMARY ---\n")
summary_kpis <- kefir_sales_prepared %>%
  summarise(
    Total_Units_Sold = sum(units_sold),
    Total_Revenue_COP = sum(total_revenue_cop),
    Total_Revenue_USD = sum(total_revenue_usd)
  )
print(summary_kpis)

# Save prepared sales dataset for Step 3 & 4
write_csv(kefir_sales_prepared, "kefir_sales_prepared.csv")
cat("\n[SUCCESS] Prepared sales dataset saved to 'kefir_sales_prepared.csv'\n")
# ==============================================================================