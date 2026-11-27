# ============================================================
# ISDS Group Mini-Project 2026
# Team D — Agreed main model (Model C), decided on 26 November 2026
# ============================================================
# This is the single place where the main model is defined.
# Team E's diagnostics and the master script use the objects created here:
#   final_model   the main regression model
#   model_df      the 288 rows used to fit it
#
# Model C rules
#   - Complete cases on all ten candidate predictors (same rule as D_model_v1.R)
#   - County Councils (CC) excluded: they contain District Councils that are
#     also in the data, so their residents would otherwise be counted twice
#   - Smoking excluded: its values are measured for wider health areas and are
#     shared by many authorities, so they do not describe each authority
# Units (corrected by the module leader): Hospital and Smoking are per 100,000
# residents.
# Run from the RStudio project root.
# ============================================================

df <- read.csv(file.path("Data", "data_clean.csv"), stringsAsFactors = FALSE)
df$Type <- sub(".* ", "", df$Authority)          # CC, DC, LB, MD, UA

candidates <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "Stage",
                "ASU", "ASB", "Participation", "Belonging")
keep <- complete.cases(df[, c(candidates, "Overall")]) & df$Type != "CC"
model_df <- df[keep, ]
stopifnot(nrow(model_df) == 288L)

# Final terms from backward elimination on these rows
# (see D_model_C_no_CC_no_Smoking.R for the elimination steps)
final_model <- lm(Overall ~ ASB + Hospital + Participation, data = model_df)
summary(final_model)
# Adjusted R-squared 0.84
# ASB           -0.855 per percentage point   (p < 0.001)
# Hospital      -0.00118 per admission, i.e. -0.12 per 100 more admissions
#               per 100,000 residents        (p = 0.020)
# Participation +0.188 per percentage point   (p = 0.001)

cat("Main model (Model C):", deparse(formula(final_model)),
    "| N =", nobs(final_model), "\n")
