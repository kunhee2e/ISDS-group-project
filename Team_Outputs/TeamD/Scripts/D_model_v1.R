# ============================================================
# ISDS Group Mini-Project 2026
# Team D — Correlation matrix and multiple linear regression
# Group 6 — Kunhee Park — 25 November 2026
# ============================================================
# Input:   Data/data_clean.csv (read-only, from Team A)
# Output:  Team_Outputs/TeamD/Outputs/Figures and Tables
# Run from the RStudio PROJECT ROOT (open ISDS_MiniProj.Rproj first).
# Packages: ggplot2, car  (install.packages(c("ggplot2", "car")) once)
# ============================================================

library(ggplot2)
library(car)        # vif()

date_tag <- "1125"
figdir   <- file.path("Team_Outputs", "TeamD", "Outputs", "Figures")
tabledir <- file.path("Team_Outputs", "TeamD", "Outputs", "Tables")
dir.create(figdir,   recursive = TRUE, showWarnings = FALSE)
dir.create(tabledir, recursive = TRUE, showWarnings = FALSE)

# Shared chart style (same as the B/C template)
col_main <- "#0072B2"   # blue
col_alt  <- "#D55E00"   # orange
save_plot <- function(p, name) {
  ggsave(file.path(figdir, paste0("D_", name, "_", date_tag, ".png")),
         p, width = 8, height = 5, units = "in", dpi = 300)
}
save_table <- function(x, name) {
  write.csv(x, file.path(tabledir, paste0("D_", name, "_", date_tag, ".csv")),
            row.names = FALSE)
}

# p-values in the agreed format: "< 0.001" when very small. Otherwise 3 d.p.,
# because 2 d.p. would turn p = 0.003 into 0.00.
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))


# ============================================================
# STEP 0 — Load the data and make the modelling decisions
# ============================================================

df <- read.csv(file.path("Data", "data_clean.csv"), stringsAsFactors = FALSE)
stopifnot(nrow(df) == 318L)

# Authority type from the last word of the name (CC, DC, LB, MD, UA)
df$Type <- sub(".* ", "", df$Authority)

# D03: Stage is a set of ordered categories, not a measurement,
# so it enters the model as a factor (Stage 0 = baseline).
df$Stage <- factor(df$Stage)

predictors <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "Stage",
                "ASU", "ASB", "Participation", "Belonging")
numeric_vars <- c(setdiff(predictors, "Stage"), "Overall")

# D02: complete-case analysis. Every model is fitted to the SAME rows,
# so that adjusted R-squared values can be compared fairly.
model_df <- df[complete.cases(df[, c(predictors, "Overall")]), ]
nrow(model_df)                       # 299 authorities (19 removed)
table(model_df$Type)


# ============================================================
# STEP 1 — Correlation matrix
# ============================================================

cor_mat <- cor(model_df[, numeric_vars])
round(cor_mat, 2)

# Correlation of each predictor with Overall, strongest first
cor_overall <- cor_mat[-nrow(cor_mat), "Overall"]
round(cor_overall[order(-abs(cor_overall))], 2)
# ASB -0.91, SACR -0.63, Belonging 0.60, Hospital -0.57, ...

# Predictor pairs with |r| >= 0.5 (possible multicollinearity)
pairs_df <- as.data.frame(as.table(cor_mat))
names(pairs_df) <- c("Var1", "Var2", "r")
pairs_df <- pairs_df[as.integer(pairs_df$Var1) < as.integer(pairs_df$Var2) &
                     abs(pairs_df$r) >= 0.5 &
                     pairs_df$Var1 != "Overall" & pairs_df$Var2 != "Overall", ]
pairs_df$r <- round(pairs_df$r, 2)
pairs_df                             # ASB-SACR 0.72, SACR-Belonging -0.68, ...

save_table(data.frame(Variable = rownames(cor_mat), round(cor_mat, 2),
                      check.names = FALSE), "corr_matrix")

# Heatmap (lower triangle only, so each pair appears once)
heat <- as.data.frame(as.table(cor_mat))
names(heat) <- c("Var1", "Var2", "r")
heat <- heat[as.integer(heat$Var1) >= as.integer(heat$Var2), ]
p_heat <- ggplot(heat, aes(x = Var2, y = Var1, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_gradient2(low = col_alt, mid = "white", high = col_main,
                       midpoint = 0, limits = c(-1, 1),
                       name = "Pearson r") +
  scale_y_discrete(limits = rev(numeric_vars)) +
  scale_x_discrete(limits = numeric_vars) +
  labs(title = "Correlations between the social health indicators",
       x = NULL, y = NULL,
       caption = paste("Complete cases, N =", nrow(model_df))) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank())
print(p_heat)
save_plot(p_heat, "corr_matrix")


# ============================================================
# STEP 2 — Full model with all ten predictors
# ============================================================

full_model <- lm(Overall ~ SACR + Litter + Hospital + Smoking + C02 + Stage +
                   ASU + ASB + Participation + Belonging, data = model_df)
summary(full_model)
# Adjusted R-squared 0.85, F-test p < 0.001
# Significant at 0.05: ASB, Hospital, Participation

vif(full_model)                      # all GVIF below 3.4: no serious multicollinearity


# ============================================================
# STEP 3 — Backward elimination
# ============================================================
# Remove the term with the largest p-value, refit, and repeat until
# every remaining term has p < 0.05. drop1() gives one F-test per term,
# so Stage (three dummy variables) is tested as a single term.

current <- full_model
steps <- data.frame(Step = 0, Removed = "-", p_value = NA,
                    Adj_R2 = summary(current)$adj.r.squared)

repeat {
  tests <- drop1(current, test = "F")[-1, ]          # row 1 is <none>
  worst <- rownames(tests)[which.max(tests[, "Pr(>F)"])]
  worst_p <- max(tests[, "Pr(>F)"])
  if (worst_p < 0.05) break
  current <- update(current, as.formula(paste(". ~ . -", worst)))
  steps <- rbind(steps, data.frame(Step = nrow(steps), Removed = worst,
                                   p_value = worst_p,
                                   Adj_R2 = summary(current)$adj.r.squared))
}

steps$p_value <- ifelse(is.na(steps$p_value), "-", fmt_p(steps$p_value))
steps$Adj_R2  <- round(steps$Adj_R2, 4)    # 4 d.p. here, as the changes are tiny
steps
# Removed in order: C02, ASU, SACR, Stage, Litter, Belonging
save_table(steps, "elimination")

final_model <- current
formula(final_model)                 # Overall ~ Hospital + Smoking + ASB + Participation
summary(final_model)                 # adjusted R-squared 0.84


# ============================================================
# STEP 4 — Final model table
# ============================================================

coefs <- summary(final_model)$coefficients
ci    <- confint(final_model)
final_table <- data.frame(
  Term     = rownames(coefs),
  Estimate = signif(coefs[, "Estimate"], 3),   # 3 s.f.: Hospital and Smoking
  CI_lower = signif(ci[, 1], 3),               # coefficients round to 0.00 at 2 d.p.
  CI_upper = signif(ci[, 2], 3),
  t_value  = round(coefs[, "t value"], 2),
  p_value  = fmt_p(coefs[, "Pr(>|t|)"])
)
final_table
save_table(final_table, "final_model")

# Interpretation, holding the other variables fixed:
# ASB:           +1 percentage point -> Overall 0.87 points lower
# Hospital:      +100 admissions     -> Overall 0.16 points lower
# Smoking:       +100 quitters       -> Overall 0.19 points higher
# Participation: +1 percentage point -> Overall 0.19 points higher


# ============================================================
# STEP 5 — Which predictor matters most? (standardised coefficients)
# ============================================================
# D06: the predictors use different units, so we refit the final model
# with every numeric variable scaled to mean 0 and SD 1. Each coefficient
# is then the change in Overall (in SDs) for a 1 SD change in that predictor.

z_df <- model_df
z_df[, numeric_vars] <- scale(z_df[, numeric_vars])
std_model <- lm(formula(final_model), data = z_df)
std_coef <- data.frame(Term = names(coef(std_model))[-1],
                       Std_coef = round(coef(std_model)[-1], 2))
std_coef <- std_coef[order(-abs(std_coef$Std_coef)), ]
std_coef                             # ASB -0.88, others below 0.10 in size
save_table(std_coef, "std_coef")

p_std <- ggplot(std_coef, aes(x = reorder(Term, abs(Std_coef)), y = Std_coef,
                              fill = Std_coef > 0)) +
  geom_col(width = 0.6) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_text(aes(label = sprintf("%.2f", Std_coef),
                hjust = ifelse(Std_coef > 0, -0.2, 1.2)), size = 4) +
  scale_fill_manual(values = c(`TRUE` = col_main, `FALSE` = col_alt),
                    labels = c(`TRUE` = "Higher satisfaction",
                               `FALSE` = "Lower satisfaction"),
                    name = NULL) +
  scale_y_continuous(limits = c(-1.05, 0.3)) +
  coord_flip() +
  labs(title = "Relative strength of each indicator in the final model",
       x = NULL,
       y = "Change in satisfaction (SDs) for a 1 SD increase in the indicator",
       caption = paste("Standardised coefficients, N =", nrow(model_df))) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
print(p_std)
save_plot(p_std, "std_coef")


# ============================================================
# STEP 6 — Sensitivity checks
# ============================================================
# (a) County Councils (CC) contain District Councils (DC) that are also in
#     the data, so some residents are counted twice. Refit without the CCs
#     (11 CCs are left in model_df; the other 16 were already dropped
#     because their Litter value is missing).
# (b) The final model needs only four variables, so it can use more rows
#     (rows with missing Litter or C02 no longer need to be dropped).

no_cc_df <- model_df[model_df$Type != "CC", ]
model_no_cc <- lm(formula(final_model), data = no_cc_df)

all_rows_df <- df[complete.cases(df[, c(all.vars(formula(final_model)))]), ]
model_all_rows <- lm(formula(final_model), data = all_rows_df)

compare <- function(m, label) {
  s <- summary(m)$coefficients
  data.frame(Model = label, N = nobs(m), Term = rownames(s),
             Estimate = signif(s[, 1], 3), p_value = fmt_p(s[, 4]),
             Adj_R2 = round(summary(m)$adj.r.squared, 2))
}
sensitivity <- rbind(compare(final_model,    "Final model"),
                     compare(model_no_cc,    "Without County Councils"),
                     compare(model_all_rows, "All available rows"))
sensitivity
# The estimates and p-values hardly change in either check.
# (The "All available rows" model includes all 27 CCs.)
save_table(sensitivity, "sensitivity")


# ============================================================
# STEP 7 — Handover to Team E (diagnostics)
# ============================================================
# Team E should run the diagnostics on exactly this model and these rows.
# Start Team E's script with:
#   source("Team_Outputs/TeamD/Scripts/D_model_v1.R")
# This reruns this script, so these objects are then available:
#   final_model  the final regression model
#   model_df     the 299 rows used to fit it
# Do not use rm(list = ls()) afterwards, and do not reuse these two names.

cat("Team D finished. Final model:", deparse(formula(final_model)),
    "| N =", nobs(final_model), "\n")
