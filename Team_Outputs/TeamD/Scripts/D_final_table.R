# ============================================================
# ISDS Group Mini-Project 2026
# Team D — One results table for the main model (Model C)
# Written 27 November 2026 for the slides and the report
# ============================================================
# Uses the main model defined in D_final_model.R (N = 288).
# Output: Team_Outputs/TeamD/Outputs/Tables/D_final_table_1127.csv
#
# Each row says how much Overall satisfaction (percentage points) changes
# when one predictor increases by the stated amount, holding the other two
# fixed. Hospital is reported per 100 more admissions per 100,000 residents,
# because its effect per single admission is too small to read.
# Std_coef compares the three predictors on the same scale
# (change in SDs of Overall per 1 SD increase in the predictor).
# Run from the RStudio project root.
# ============================================================

source(file.path("Team_Outputs", "TeamD", "Scripts", "D_final_model.R"))

tabledir <- file.path("Team_Outputs", "TeamD", "Outputs", "Tables")

terms <- c("ASB", "Participation", "Hospital")
step  <- c(ASB = 1, Participation = 1, Hospital = 100)
unit  <- c(ASB           = "+1 percentage point",
           Participation = "+1 percentage point",
           Hospital      = "+100 admissions per 100,000 residents")

est <- coef(final_model)[terms]
ci  <- confint(final_model)[terms, ]
p   <- summary(final_model)$coefficients[terms, "Pr(>|t|)"]

# Standardized coefficients: refit with every variable scaled to SD 1
std_model <- lm(scale(Overall) ~ scale(ASB) + scale(Hospital) +
                  scale(Participation), data = model_df)
std_coef <- coef(std_model)[paste0("scale(", terms, ")")]

format_p <- function(x) ifelse(x < 0.001, "< 0.001", sprintf("%.3f", x))

final_table <- data.frame(
  Predictor   = terms,
  Increase    = unit[terms],
  Effect      = round(est * step[terms], 2),
  CI_lower    = round(ci[, 1] * step[terms], 2),
  CI_upper    = round(ci[, 2] * step[terms], 2),
  p_value     = format_p(p),
  Std_coef    = round(std_coef, 2),
  row.names   = NULL
)

write.csv(final_table, file.path(tabledir, "D_final_table_1127.csv"),
          row.names = FALSE)

print(final_table)
cat("N =", nobs(final_model),
    "| Adjusted R-squared =", round(summary(final_model)$adj.r.squared, 2),
    "\n")
