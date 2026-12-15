# ISDS Group Mini-Project 2026 — Master Analysis Script
# Kunhee Park, Jewoo Lee | Updated 15 December 2026
# Open the project's .Rproj file, then run this script from the project root.

# STEP 1 — Data checks and shared data (Team A: Jewoo Lee)
source("QA/A_cleaning_1122.R", local = new.env())   # QA flags and Data/data_clean.csv
data <- read.csv("Data/data_clean.csv")
print(dim(data))
print(colSums(is.na(data)))

# STEP 2 — Team B: EDA (Yan Lin)
source("Team_Outputs/TeamB/Scripts/B_Revised.R", local = new.env())

# STEP 3 — Team C: EDA (HaoXuan Li)
source("Team_Outputs/TeamC/Scripts/C_Revised.R", local = new.env())

# STEP 4 — Team D: Regression (Kunhee Park)
# Model A: original model on all authorities (kept as a comparison)
source("Team_Outputs/TeamD/Scripts/D_model_v1.R", local = new.env())

# Model comparisons: excluding CCs, with and without Smoking
source("Team_Outputs/TeamD/Scripts/D_model_B_no_CC_keep_Smoking.R",
       local = new.env())
source("Team_Outputs/TeamD/Scripts/D_model_C_no_CC_no_Smoking.R",
       local = new.env())

# One table comparing Models A, B and C (for the report)
source("Team_Outputs/TeamD/Scripts/D_model_comparison.R", local = new.env())

# Main model (Model C): County Councils and Smoking excluded
source("Team_Outputs/TeamD/Scripts/D_final_model.R")

# One results table for the main model (for the slides and the report)
source("Team_Outputs/TeamD/Scripts/D_final_table.R", local = new.env())

# STEP 5 — Team E: Diagnostics (Yuanyuan Wang)
source(
  "Team_Outputs/TeamE/Scripts/E_diagnostics_1125.R",
  local = new.env()
)

# STEP 6 — Report: Appendix A code (reproduces every number in Sections 1-3)
source("Report/report_appendix_code.R", local = new.env())

# STEP 7 — Report: Figures 1-7 (saved to Report/figures/)
source("Report/report_figures.R", local = new.env())

# STEP 8 — Final check
stopifnot(nobs(final_model) == 288L)   # Model C
cat("Master script run finished.\n")
