# ============================================================
# ISDS Group Mini-Project 2026
# Team D — One table comparing Models A, B and C (for the report)
# Kunhee Park — 25 November 2026
# ============================================================
# Model A: all authorities, complete cases (main model)
# Model B: County Councils (CC) excluded, Smoking kept
# Model C: County Councils and Smoking excluded
# All three use the same complete-case rule as D_model_v1.R.
# Run from the RStudio project root. Packages: none beyond base R.
# ============================================================

date_tag <- "1125"
tabledir <- file.path("Team_Outputs", "TeamD", "Outputs", "Tables")
dir.create(tabledir, recursive = TRUE, showWarnings = FALSE)

df <- read.csv(file.path("Data", "data_clean.csv"), stringsAsFactors = FALSE)
df$Type <- sub(".* ", "", df$Authority)        # CC, DC, LB, MD, UA

predictors <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "Stage",
                "ASU", "ASB", "Participation", "Belonging")
complete <- complete.cases(df[, c(predictors, "Overall")])

data_A  <- df[complete, ]                       # 299 rows
data_BC <- df[complete & df$Type != "CC", ]     # 288 rows

f_with    <- Overall ~ ASB + Hospital + Participation + Smoking
f_without <- Overall ~ ASB + Hospital + Participation

models <- list(
  "A: all authorities"       = lm(f_with,    data = data_A),
  "B: CC excluded"           = lm(f_with,    data = data_BC),
  "C: CC and Smoking excluded" = lm(f_without, data = data_BC)
)

# Standardised coefficients: refit with every variable scaled to mean 0, SD 1
std_coef <- function(model) {
  d <- model$model
  d[] <- lapply(d, function(x) as.numeric(scale(x)))
  coef(lm(formula(model), data = d))[-1]
}

fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))

terms <- c("ASB", "Hospital", "Participation", "Smoking")
rows <- lapply(names(models), function(name) {
  m <- models[[name]]
  s <- summary(m)$coefficients
  z <- std_coef(m)
  out <- data.frame(Model = name, N = nobs(m),
                    Adj_R2 = round(summary(m)$adj.r.squared, 2))
  for (t in terms) {
    if (t %in% rownames(s)) {
      out[[paste0(t, "_coef")]] <- signif(s[t, "Estimate"], 3)
      out[[paste0(t, "_std")]]  <- round(z[t], 2)
      out[[paste0(t, "_p")]]    <- fmt_p(s[t, "Pr(>|t|)"])
    } else {
      out[[paste0(t, "_coef")]] <- "-"
      out[[paste0(t, "_std")]]  <- "-"
      out[[paste0(t, "_p")]]    <- "-"
    }
  }
  out
})
comparison <- do.call(rbind, rows)
print(t(comparison))
# ASB stays at about -0.87 to -0.88 (SD units, p < 0.001) in every model,
# and adjusted R-squared stays at 0.84, so Model A is robust.

write.csv(comparison,
          file.path(tabledir, paste0("D_model_comparison_", date_tag, ".csv")),
          row.names = FALSE)
