
# ============================================================
# ISDS Group Mini-Project 2026
# Master Analysis Script — Group 6
# ============================================================

# Run from the RStudio project root.


# ============================================================
# STEP 1 — Load Shared Data
# ============================================================

data <- read.csv("Data/data_clean.csv")

dim(data)
names(data)
colSums(is.na(data))


# ============================================================
# STEP 2 — Team B: Exploratory Data Analysis
# ============================================================

# Team B: Yan Lin
# Variables: SACR, Litter, ASB, ASU, Hospital

# Add Team B's final script here when available.
# source("Team_Outputs/TeamB/Scripts/B_Revised.R")


# ============================================================
# STEP 3 — Team C: Exploratory Data Analysis
# ============================================================

# Team C: HaoXuan Li
# Variables: Smoking, C02, Stage,
# Participation, Belonging, Overall

# Uncomment this line when integrating Team C.
# source("Team_Outputs/TeamC/Scripts/C_Revised.R")


# ============================================================
# STEP 4 — Team D: Multiple Linear Regression
# ============================================================

# Team D: Kunhee Park

# Correlation matrix, backward elimination, final model and sensitivity checks.
# Creates final_model and model_df, which Team E's diagnostics use.
source("Team_Outputs/TeamD/Scripts/D_model_v1.R")


# ============================================================
# STEP 5 — Team E: Model Diagnostics
# ============================================================

# Team E: Yuanyuan Wang

# Add Team E's diagnostics after Team D's model.
# The diagnostics must use the agreed fitted model.


# ============================================================
# STEP 6 — Final Integration & Validation
# ============================================================

# Check:
# 1. All scripts run in the correct order.
# 2. Models and diagnostics use consistent observations.
# 3. Figures and tables match the final outputs.
# 4. All exclusions and transformations are documented.

cat("Master script setup completed.\n")
