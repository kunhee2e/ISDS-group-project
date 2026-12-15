# ============================================================
# ISDS Group Mini-Project 2026 — Team B EDA (Revised)
# Based on Yan Lin's five original B_*.R scripts
# Organisation and reproducibility review for Team A, 23 Nov 2026
# ============================================================
# Purpose: Descriptive EDA and bivariate correlations only.
# Input: Data/data_clean.csv (read-only)
# Output: Team_Outputs/TeamB/Outputs/Figures and Tables
# Run from the RStudio PROJECT ROOT:
# source("Team_Outputs/TeamB/Scripts/B_Revised.R")
# The original five scripts remain unchanged in Scripts/Original/.
# This script does not delete, impute, or modify the shared data.

# ============================================================
# STEP 0 — Setup and Input Validation
# ============================================================

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Install ggplot2 first: install.packages('ggplot2')")
}
library(ggplot2)

input_file <- file.path("Data", "data_clean.csv")
stopifnot(file.exists(input_file))

edaB <- read.csv(input_file, stringsAsFactors = FALSE)
required <- c("Authority", "SACR", "Litter", "Hospital", "Smoking",
              "C02", "Stage", "ASU", "ASB", "Participation",
              "Belonging", "Overall")
stopifnot(nrow(edaB) == 318L, identical(names(edaB), required))

varsB <- c("SACR", "Litter", "ASB", "ASU", "Hospital")
date_tag <- "1124"  # Original team handover label, not necessarily execution date

outdir <- file.path("Team_Outputs", "TeamB", "Outputs")
figdir <- file.path(outdir, "Figures")
tabledir <- file.path(outdir, "Tables")
dir.create(figdir, recursive = TRUE, showWarnings = FALSE)
dir.create(tabledir, recursive = TRUE, showWarnings = FALSE)

labsB <- c(
  SACR = "Serious acquisitive crimes per 1,000 people",
  Litter = "Residents reporting serious litter problems (%)",
  ASB = "Residents perceiving high ASB (%)",
  ASU = "Authorities understand ASB concerns (%)",
  Hospital = "Alcohol-related admissions per 100,000 residents"
)

save_figure <- function(plot_object, kind, variable) {
  filename <- file.path(figdir,
                        paste0("B_", kind, "_", variable, "_", date_tag, ".png"))
  ggsave(filename, plot = plot_object, width = 8, height = 5,
         units = "in", dpi = 300)
  cat("Saved figure:", filename, "\n")
}

# Use the same adjusted sample skewness definition as C_Revised.R.
skew_adjusted <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L || sd(x) == 0) return(NA_real_)
  m <- mean(x)
  g1 <- mean((x - m)^3) / (mean((x - m)^2)^1.5)
  g1 * sqrt(n * (n - 1)) / (n - 2)
}

cat("Team B input:", input_file, "\n")
cat("Authorities:", nrow(edaB), "\n")
cat("Output directory:", normalizePath(outdir), "\n")

# ============================================================
# STEP 1 — Descriptive Statistics (Match Team C CSV Schema)
# ============================================================

summaryB <- do.call(rbind, lapply(varsB, function(var) {
  x <- edaB[[var]]
  valid <- x[is.finite(x)]
  if (length(valid) < 3L) stop(paste("Not enough valid values:", var))

  data.frame(
    Variable = var,
    ValidN = length(valid),
    Missing = sum(is.na(x)),
    Mean = mean(valid),
    SD = sd(valid),
    Min = min(valid),
    Q1 = unname(quantile(valid, 0.25)),
    Median = median(valid),
    Q3 = unname(quantile(valid, 0.75)),
    Max = max(valid),
    Skew = skew_adjusted(valid)
  )
}))

summaryB_display <- summaryB
numeric_cols <- setdiff(names(summaryB_display),
                        c("Variable", "ValidN", "Missing"))
summaryB_display[numeric_cols] <- lapply(
  summaryB_display[numeric_cols], round, digits = 2
)
print(summaryB_display, row.names = FALSE)
write.csv(summaryB_display,
          file.path(tabledir, paste0("B_summary_", date_tag, ".csv")),
          row.names = FALSE)

# ============================================================
# STEP 2 — Distributions (Two Figures per Variable)
# ============================================================

for (var in varsB) {
  valid <- edaB[[var]][is.finite(edaB[[var]])]
  plot_data <- data.frame(Value = valid)
  ref_lines <- data.frame(Line = c("Mean", "Median"),
                          Value = c(mean(valid), median(valid)))

  # Match Team C: density-scaled histogram + density guide.
  p_hist <- ggplot(plot_data, aes(x = Value)) +
    geom_histogram(aes(y = after_stat(density)), bins = 25,
                   fill = "grey85", colour = "white") +
    geom_density(colour = "grey30", linewidth = 0.8) +
    geom_vline(data = ref_lines,
               aes(xintercept = Value, colour = Line, linetype = Line),
               inherit.aes = FALSE, linewidth = 0.9) +
    scale_colour_manual(values = c(Mean = "#D55E00", Median = "#0072B2")) +
    scale_linetype_manual(values = c(Mean = "solid", Median = "dashed")) +
    labs(title = paste("Distribution of", var),
         x = unname(labsB[[var]]), y = "Density",
         caption = paste0("Non-missing authorities: ", length(valid))) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
  save_figure(p_hist, "hist", var)

  p_box <- ggplot(plot_data, aes(x = "", y = Value)) +
    geom_boxplot(fill = "#56B4E9", colour = "grey30") +
    labs(title = paste("Boxplot of", var), x = NULL,
         y = unname(labsB[[var]]),
         caption = "Boxplot points are exploratory; refer to Team A's IQR flags.") +
    theme_minimal(base_size = 14)
  save_figure(p_box, "box", var)
}

# ============================================================
# STEP 3 — Correlations with Overall + Scatterplots
# ============================================================
# Pearson correlations are unadjusted, NOT causal effects.

corB <- do.call(rbind, lapply(varsB, function(var) {
  keep <- complete.cases(edaB[, c(var, "Overall")])
  pairs <- edaB[keep, c(var, "Overall"), drop = FALSE]
  stopifnot(nrow(pairs) >= 3L)

  ct <- cor.test(pairs[[var]], pairs$Overall, method = "pearson")
  r <- unname(ct$estimate)

  # Match Team C: orange linear fit and green dashed LOWESS guide.
  lo <- lowess(pairs[[var]], pairs$Overall)
  lowess_data <- data.frame(Value = lo$x, Overall = lo$y)

  p_scatter <- ggplot(pairs, aes(x = .data[[var]], y = Overall)) +
    geom_point(colour = "#0072B2", alpha = 0.55, size = 1.7) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                colour = "#D55E00", linewidth = 0.9) +
    geom_line(data = lowess_data,
              aes(x = Value, y = Overall), inherit.aes = FALSE,
              colour = "#009E73", linetype = "dashed", linewidth = 0.9) +
    labs(title = sprintf("Overall vs %s (Pearson r = %.2f)", var, r),
         x = unname(labsB[[var]]), y = "Overall satisfaction (%)",
         caption = paste0("N = ", nrow(pairs),
                          "; orange = linear fit; green dashed = LOWESS. Exploratory only.")) +
    theme_minimal(base_size = 14)
  save_figure(p_scatter, "scatter", var)

  data.frame(Variable = var, ValidN = nrow(pairs),
             Pearson_r = r, P_value = ct$p.value)
}))

corB_display <- corB
corB_display$Pearson_r <- signif(corB_display$Pearson_r, 3)
corB_display$P_value <- signif(corB_display$P_value, 3)
print(corB_display, row.names = FALSE)
write.csv(corB,
          file.path(tabledir, paste0("B_correlations_", date_tag, ".csv")),
          row.names = FALSE)

# ============================================================
# STEP 4 — Reference Team A's Existing IQR Review List
# ============================================================
# No observations are deleted and no new flags are redefined.

qa_file <- file.path("QA", "A_IQR_flags_1122.csv")
if (file.exists(qa_file)) {
  qa_flags <- read.csv(qa_file, stringsAsFactors = FALSE)
  stopifnot(all(c("Authority", "Variable", "Value") %in% names(qa_flags)))
  b_flags <- qa_flags[qa_flags$Variable %in% varsB, , drop = FALSE]
  write.csv(b_flags,
            file.path(tabledir,
                      paste0("B_QA_flag_reference_", date_tag, ".csv")),
            row.names = FALSE)
  cat("Team B variable-level QA flags:", nrow(b_flags), "\n")
} else {
  message("Team A IQR review not found; no new outlier flags generated.")
}

# ============================================================
# STEP 5 — Output Validation
# ============================================================

expected_figures <- unlist(lapply(c("hist", "box", "scatter"), function(kind) {
  file.path(figdir, paste0("B_", kind, "_", varsB, "_", date_tag, ".png"))
}))
stopifnot(length(expected_figures) == 15L, all(file.exists(expected_figures)))
stopifnot(file.exists(file.path(tabledir,
                               paste0("B_summary_", date_tag, ".csv"))))
stopifnot(file.exists(file.path(tabledir,
                               paste0("B_correlations_", date_tag, ".csv"))))
cat("Team B EDA completed: 15 figures, two principal CSV tables.\n")
cat("The original B_*.R scripts and shared CSV remain unchanged.\n")
