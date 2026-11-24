# ============================================================
# ISDS Group Mini-Project 2026 | Team D companion analysis
# Model B - CC excluded, Smoking retained
#
# Run from the RStudio project root (folder with Data/ and the .Rproj).
# Input:   Data/data_clean.csv (read-only)
# Outputs: Team_Outputs/TeamD/Outputs/{Tables,Figures}/B_no_CC_keep_Smoking
# Packages: ggplot2, car
# ============================================================

library(ggplot2)
library(car)

date_tag <- "1125"  # Match the naming convention in D_model_v1.R.
variant <- "B_no_CC_keep_Smoking"
model_label <- "Model B - CC excluded, Smoking retained"
include_smoking <- TRUE
input <- file.path("Data", "data_clean.csv")
if (!file.exists(input)) {
  stop("Open ISDS_MiniProj.Rproj and run from the project root containing Data/.")
}

figdir <- file.path("Team_Outputs", "TeamD", "Outputs", "Figures", variant)
tabledir <- file.path("Team_Outputs", "TeamD", "Outputs", "Tables", variant)
dir.create(figdir, recursive = TRUE, showWarnings = FALSE)
dir.create(tabledir, recursive = TRUE, showWarnings = FALSE)

col_main <- "#0072B2"
col_alt <- "#D55E00"
output_name <- function(name, extension) {
  paste0("D_", name, "_", date_tag, ".", extension)
}
save_table <- function(x, name) {
  write.csv(x, file.path(tabledir, output_name(name, "csv")), row.names = FALSE)
}
save_plot <- function(p, name) {
  ggsave(file.path(figdir, output_name(name, "png")), p,
         width = 8, height = 5, units = "in", dpi = 300)
}
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))

# STEP 0 — The same eligibility rule and same rows in both alternatives.
# Apply D's original full-model complete-case rule before changing the formula.
# Record source row numbers (excluding the CSV header) for Team E.
df <- read.csv(input, stringsAsFactors = FALSE)
d_predictors <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "Stage",
                  "ASU", "ASB", "Participation", "Belonging")
required <- c("Authority", "Overall", d_predictors)
stopifnot(all(required %in% names(df)), !anyNA(df$Authority),
          !anyDuplicated(df$Authority))
df$Type <- sub(".* ", "", df$Authority)
df$Stage <- factor(df$Stage)
d_complete <- complete.cases(df[, c("Overall", d_predictors)])
selected <- d_complete & df$Type != "CC"
model_df <- droplevels(df[selected, ])
predictors <- d_predictors[include_smoking | d_predictors != "Smoking"]
numeric_vars <- c(setdiff(predictors, "Stage"), "Overall")
save_table(data.frame(Source_row = which(selected),
                      Authority = model_df$Authority, Type = model_df$Type),
           "sample")

# STEP 1 — Correlation matrix and lower-triangle heatmap.
cor_mat <- cor(model_df[, numeric_vars])
save_table(data.frame(Variable = rownames(cor_mat), round(cor_mat, 2),
                      check.names = FALSE), "corr_matrix")
heat <- as.data.frame(as.table(cor_mat))
names(heat) <- c("Var1", "Var2", "r")
heat <- heat[as.integer(heat$Var1) >= as.integer(heat$Var2), ]
p_heat <- ggplot(heat, aes(x = Var2, y = Var1, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_fill_gradient2(low = col_alt, mid = "white", high = col_main,
                       midpoint = 0, limits = c(-1, 1), name = "Pearson r") +
  scale_y_discrete(limits = rev(numeric_vars)) +
  scale_x_discrete(limits = numeric_vars) +
  labs(title = "Correlations between the social health indicators",
       x = NULL, y = NULL, caption = paste(model_label, "| N =", nrow(model_df))) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
save_plot(p_heat, "corr_matrix")

# STEP 2 — Full candidate model and VIF/GVIF.
# Stage is a factor. Its multiple degrees of freedom are shown in the GVIF table.
full_model <- lm(reformulate(predictors, "Overall"), data = model_df)
vif_table <- vif(full_model)
save_table(data.frame(Term = rownames(vif_table), vif_table, check.names = FALSE),
           "full_vif")

coefficient_table <- function(model) {
  s <- summary(model)$coefficients
  ci <- confint(model)
  data.frame(Term = rownames(s), Estimate = signif(s[, 1], 3),
             CI_lower = signif(ci[, 1], 3), CI_upper = signif(ci[, 2], 3),
             t_value = round(s[, 3], 2), p_value = fmt_p(s[, 4]))
}
save_table(coefficient_table(full_model), "full_model")

# STEP 3 — Re-run D's backward elimination as a separate exploratory analysis.
# The resulting formula can differ from the pre-specified comparison formula.
current <- full_model
steps <- data.frame(Step = 0L, Removed = "-", p_value = "-",
                    Adj_R2 = summary(current)$adj.r.squared)
while (length(attr(terms(current), "term.labels")) > 0L) {
  tests <- drop1(current, test = "F")[-1, , drop = FALSE]
  p_values <- tests[, "Pr(>F)"]
  if (anyNA(p_values)) stop("A candidate term cannot be tested. Check rank and factor levels.")
  worst <- which.max(p_values)
  if (p_values[worst] < 0.05) break
  removed <- rownames(tests)[worst]
  keep <- setdiff(attr(terms(current), "term.labels"), removed)
  next_formula <- if (length(keep)) reformulate(keep, "Overall") else Overall ~ 1
  current <- lm(next_formula, data = model_df)
  steps <- rbind(steps, data.frame(Step = nrow(steps), Removed = removed,
                                   p_value = fmt_p(p_values[worst]),
                                   Adj_R2 = summary(current)$adj.r.squared))
}
backward_model <- current
steps$Adj_R2 <- round(steps$Adj_R2, 4)
save_table(steps, "elimination")
save_table(coefficient_table(backward_model), "backward_model")

# STEP 4 — Main comparison: fix the final terms on the same 288 rows.
# The B/C comparison isolates the single change in the Smoking term.
comparison_terms <- c("Hospital", "Smoking", "ASB", "Participation")
if (!include_smoking) comparison_terms <- setdiff(comparison_terms, "Smoking")
comparison_formula <- reformulate(comparison_terms, "Overall")
final_model <- lm(comparison_formula, data = model_df)
save_table(coefficient_table(final_model), "final_model")

# STEP 5 — Standardise using this model's actual fitting rows.
z_df <- model_df
vars <- all.vars(comparison_formula)
z_df[, vars] <- scale(z_df[, vars])
std_model <- lm(comparison_formula, data = z_df)
std_coef <- data.frame(Term = names(coef(std_model))[-1],
                       Std_coef = round(coef(std_model)[-1], 2))
std_coef <- std_coef[order(-abs(std_coef$Std_coef)), ]
save_table(std_coef, "std_coef")
p_std <- ggplot(std_coef, aes(x = reorder(Term, abs(Std_coef)), y = Std_coef,
                             fill = Std_coef > 0)) +
  geom_col(width = 0.6) + geom_hline(yintercept = 0, colour = "grey40") +
  geom_text(aes(label = sprintf("%.2f", Std_coef)),
            hjust = ifelse(std_coef$Std_coef > 0, -0.2, 1.2), size = 4) +
  scale_fill_manual(values = c("TRUE" = col_main, "FALSE" = col_alt), guide = "none") +
  scale_y_continuous(limits = c(-1.05, 0.3)) + coord_flip() +
  labs(title = "Relative strength of each indicator in the comparison model",
       x = NULL, y = "Change in satisfaction (SDs) for a 1 SD increase",
       caption = paste(model_label, "| N =", nobs(final_model))) +
  theme_minimal(base_size = 12)
save_plot(p_std, "std_coef")

# STEP 6 — Sensitivity: both variants use the same B-formula availability rule.
available_columns <- c("Overall", "Hospital", "Smoking", "ASB", "Participation")
available_df <- df[df$Type != "CC" & complete.cases(df[, available_columns]), ]
available_model <- lm(comparison_formula, data = available_df)
summarise_fit <- function(model, label) {
  e <- residuals(model)
  h <- hatvalues(model)
  data.frame(Model = label, Formula = paste(deparse(formula(model)), collapse = " "),
             N = nobs(model), R2 = summary(model)$r.squared,
             Adj_R2 = summary(model)$adj.r.squared,
             RMSE = sqrt(mean(e^2)), LOO_RMSE = sqrt(mean((e / (1 - h))^2)),
             AIC = AIC(model))
}
save_table(rbind(summarise_fit(full_model, "Full candidate"),
                 summarise_fit(backward_model, "Backward-selected candidate"),
                 summarise_fit(final_model, "Fixed comparison"),
                 summarise_fit(available_model, "Fixed comparison, available rows")),
           "model_fit")
save_table(rbind(cbind(Model = "Fixed comparison", N = nobs(final_model),
                       coefficient_table(final_model)),
                 cbind(Model = "Available non-CC rows", N = nobs(available_model),
                       coefficient_table(available_model))), "sensitivity")

# STEP 7 — Diagnostic handover. HC3 allows unequal error variance.
# It does not account for dependence within unidentified smoking service areas.
x <- model.matrix(final_model)
e <- residuals(final_model)
h <- hatvalues(final_model)
bread <- solve(crossprod(x))
hc3_se <- sqrt(diag(bread %*% crossprod(x * (e / (1 - h))) %*% bread))
est <- coef(final_model)
rdf <- df.residual(final_model)
margin <- qt(0.975, rdf) * hc3_se
save_table(data.frame(Term = names(est), Estimate = est, HC3_SE = hc3_se,
                      CI_lower = est - margin, CI_upper = est + margin,
                      p_value = 2 * pt(-abs(est / hc3_se), rdf)), "hc3")
bp_lm <- lm(I(e^2) ~ x[, -1])
bp <- nobs(final_model) * summary(bp_lm)$r.squared
save_table(data.frame(N = nobs(final_model), Studentized_BP = bp,
                      BP_df = ncol(x) - 1,
                      BP_p = pchisq(bp, ncol(x) - 1, lower.tail = FALSE),
                      Shapiro_p = shapiro.test(e)$p.value,
                      Max_VIF = max(vif(final_model))), "diagnostics")
cd <- cooks.distance(final_model)
influence_table <- data.frame(Source_row = which(selected),
                              Authority = model_df$Authority,
                              Fitted = fitted(final_model), Residual = e,
                              Studentized_residual = rstudent(final_model),
                              Leverage = h, Cook = cd,
                              Review_leverage = h > 2 * ncol(x) / nobs(final_model),
                              Review_Cook = cd > 4 / nobs(final_model))
save_table(influence_table[order(cd, decreasing = TRUE), ], "influence")

diagnostic_plot <- function() {
  png(file.path(figdir, output_name("diagnostics", "png")),
      width = 8, height = 5, units = "in", res = 300)
  on.exit(dev.off(), add = TRUE)
  par(mfrow = c(2, 2), mar = c(4, 4, 2, 1), oma = c(0, 0, 2, 0))
  plot(final_model, which = c(1, 2, 3, 5), id.n = 2, sub.caption = model_label)
}
diagnostic_plot()

review_cases <- list("Without Tower Hamlets" = model_df$Authority != "Tower Hamlets LB",
                     "Without Smoking 725 group" = model_df$Smoking != 725)
review_results <- lapply(names(review_cases), function(label) {
  fit <- lm(comparison_formula, data = model_df[review_cases[[label]], ])
  cbind(Model = label, N = nobs(fit), coefficient_table(fit))
})
save_table(do.call(rbind, review_results), "influence_sensitivity")

cat(model_label, "| N =", nobs(final_model), "\n")
cat("Fixed comparison:", deparse(formula(final_model)), "\n")
cat("Exploratory backward:", deparse(formula(backward_model)), "\n")
cat("Outputs:", tabledir, "and", figdir, "\n")
