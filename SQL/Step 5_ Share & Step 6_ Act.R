# ==============================================================================
# PROJECT: Colombian Kefir Commercial Sales Analysis
# STEP 5: SHARE (Executive Reporting, KPI Tables, & Stakeholder Deliverables)
# ==============================================================================
# 
# 5.0 OBJECTIVE & KEY ACTIONS:
# ----------------------------
# OBJECTIVE:
#   To summarize commercial revenue findings, export executive-ready KPI tables, 
#   and format structured narrative summaries for retail stakeholders and regional 
#   distributors across Colombia.
#
# KEY ACTIONS:
#   1. Import processed sales dataset (`kefir_sales_processed.csv`).
#   2. Build an Executive Revenue Summary Table across sales channels and product lines.
#   3. Calculate channel contribution percentages and gross margin proxies.
#   4. Print structured data log summaries directly to the R Console.
#   5. Export executive spreadsheet report (`kefir_sales_executive_summary.csv`).
# ==============================================================================

# 5.1 Load Required Packages & Data
# ---------------------------------
if (!require("tidyverse")) install.packages("tidyverse")
library(tidyverse)

kefir_sales <- read_csv("Backup datasets/Colombian Kefir Dataset/Sales Analysis/kefir_sales_processed.csv", show_col_types = FALSE)

# 5.2 Build Executive Summary Table by Sales Channel
# --------------------------------------------------
channel_summary_report <- kefir_sales %>%
  group_by(channel) %>%
  summarise(
    Total_Orders = n(),
    Units_Sold = sum(units_sold),
    Total_Revenue_COP = sum(total_revenue_cop),
    Total_Revenue_USD = sum(total_revenue_usd),
    Avg_Unit_Price_COP = round(mean(unit_price_cop), 0),
    Revenue_Share_Pct = round((sum(total_revenue_cop) / sum(kefir_sales$total_revenue_cop)) * 100, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Revenue_COP))

cat("\n================ EXECUTIVE CHANNEL SUMMARY REPORT ================\n")
print(as.data.frame(channel_summary_report))

# 5.3 Build Category Performance Summary Table
# --------------------------------------------
category_summary_report <- kefir_sales %>%
  group_by(kefir_base_type) %>%
  summarise(
    Total_Orders = n(),
    Units_Sold = sum(units_sold),
    Total_Revenue_COP = sum(total_revenue_cop),
    Total_Revenue_USD = sum(total_revenue_usd),
    Volume_Share_Pct = round((sum(units_sold) / sum(kefir_sales$units_sold)) * 100, 1),
    Revenue_Share_Pct = round((sum(total_revenue_cop) / sum(kefir_sales$total_revenue_cop)) * 100, 1),
    .groups = "drop"
  )

cat("\n================ CATEGORY SUMMARY REPORT (MILK VS WATER) ================\n")
print(as.data.frame(category_summary_report))

# 5.4 Export Executive Shareable Deliverables
# ------------------------------------------
write_csv(channel_summary_report, "kefir_sales_channel_summary.csv")
write_csv(category_summary_report, "kefir_sales_category_summary.csv")

cat("\n[SUCCESS] Step 5 complete. Reports exported to CSV.\n\n")

# ==============================================================================
# PROJECT: Colombian Kefir Commercial Sales Analysis
# STEP 6: ACT (Strategic Recommendations & Commercial Action Plan)
# ==============================================================================
# 
# 6.0 OBJECTIVE & KEY ACTIONS:
# ----------------------------
# OBJECTIVE:
#   To translate sales channel metrics, price sensitivity, and regional revenue 
#   data into actionable commercial recommendations, channel expansion strategies, 
#   and inventory optimization plans.
#
# KEY ACTIONS:
#   1. Formulate a Strategic Business Action Matrix for commercial operations.
#   2. Define channel-specific retail expansion guidelines.
#   3. Build pricing and SKU packaging optimization plans.
#   4. Export executive strategy text file (`kefir_commercial_strategy_roadmap.txt`).
# ==============================================================================

# 6.1 Strategic Action Plan Matrix
# --------------------------------
commercial_action_matrix <- tibble::tribble(
  ~Pillar, ~Empirical_Finding, ~Strategic_Action, ~Target_Channel_or_Region,
  
  "Channel Expansion", 
  "Supermarkets generate 44.3% of total revenue ($80.51M COP) on 4,290 units.", 
  "Prioritize shelf-space acquisition in Carulla & Éxito for 1000ml family formats.", 
  "Supermarket Channel",
  
  "Product Mix Optimization", 
  "Milk Kefir commands 64.6% of revenue; Water Kefir commands 54.6% of unit volume.", 
  "Position Milk Kefir as high-margin premium retail; position Water Kefir as high-turnover daily hydration.", 
  "Product Marketing",
  
  "E-Commerce & DTC Scaling", 
  "Direct-to-Consumer yields high average unit price ($19,600 COP) with strong margins.", 
  "Bundle 1000ml Water and Milk Kefir multipacks on e-commerce to increase average cart size.", 
  "DTC / E-Commerce Channel",
  
  "Artisan & Niche Expansion", 
  "Artisanal Goat Milk Kefir achieved highest unit price ($35,000 COP) in Boyacá.", 
  "Expand specialty specialty/goat milk lines into high-income specialty stores in Medellín and Bogotá.", 
  "Boyacá & Cundinamarca Specialty Retail"
)

cat("================ STEP 6: COMMERCIAL ACTION MATRIX ================\n\n")
print(as.data.frame(commercial_action_matrix))

# 6.2 Export Commercial Roadmap Document
# --------------------------------------
roadmap_text <- "
COLOMBIAN KEFIR COMMERCIAL SALES ANALYSIS - STRATEGIC ACTION ROADMAP

1. CHANNEL ALLOCATION STRATEGY:
   - Supermarket Anchor (Carulla/Éxito): Focus primary distribution of 1000ml Milk Kefir 
     and 280ml Water Kefir units to maximize high-volume retail throughput.
   - Specialty Health Stores: Expand high-margin inventory (Flavored and Goat Milk Kefir) 
     where premium price acceptance ($21,200–$35,000 COP) is validated.

2. PRICING & SKU PACKAGING GUIDELINES:
   - Water Kefir Line: Maintain entry price point of $8,500 COP for 280ml impulse-buy sizes 
     and $11,000 COP for 500ml artisan panela variants to drive adoption volume.
   - Milk Kefir Line: Maintain $25,000 COP premium positioning for standard 1000ml family units.

3. REGIONAL GROWTH TARGETS:
   - Priority 1 (Tier 1 Markets): Cundinamarca ($73.20M COP) and Antioquia ($32.83M COP).
   - Priority 2 (Growth Markets): Valle del Cauca ($24.02M COP) and Risaralda ($22.72M COP).
"

writeLines(roadmap_text, "kefir_commercial_strategy_roadmap.txt")
cat("\n[SUCCESS] Step 6 complete. Commercial roadmap exported to 'kefir_commercial_strategy_roadmap.txt'\n")
# ==============================================================================