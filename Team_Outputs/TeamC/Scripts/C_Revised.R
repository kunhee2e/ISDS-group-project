# ============================================================
# ISDS Group Mini-Project 2026 — Team C EDA (Revised)
# Revision of the original "EDA c PROJECT.R" by Team C
# Prepared for Team A / Team C review, 22 November 2026
# ============================================================
# Purpose: Exploratory summaries and figures, NOT final modelling.
# Input:   data_clean.csv (the common QA-validated team dataset)
# Output:  outputs/TeamC/ (CSV tables and 8 x 5 inch PNG figures)
# Run this file from the ISDS project directory.
# The original data and data_clean.csv are never overwritten.

# ============================================================
# STEP 0 — Setup and Input Validation
# ============================================================

# Requires ggplot2. All other statistical functions are from base R.
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Package 'ggplot2' is needed. Install it with install.packages('ggplot2').")
}
library(ggplot2)

# Shared dataset path
input_file <- file.path("Data", "data_clean.csv")

# Team C output directories
outdir <- file.path("Team_Outputs", "TeamC", "Outputs")
figdir <- file.path(outdir, "Figures")
tabledir <- file.path(outdir, "Tables")

date_tag <- "1124"  # Change if the outputs are revised on another day.
run_optional_tests <- FALSE  # Set TRUE only after discussing the extra tests.

if (!file.exists(input_file)) {
  stop("Cannot find data_clean.csv. Check getwd() and the project folder.")
}
council <- read.csv(input_file, stringsAsFactors = FALSE)

required <- c("Authority", "Smoking", "C02", "Stage", "Participation",
              "Belonging", "Overall")
stopifnot(nrow(council) == 318L, all(required %in% names(council)))

# Keep ALL 318 authorities for the main EDA (no automatic CC exclusions).
edaC <- council
# Extract the authority-type suffix ONLY for an optional descriptive table.
edaC$Type <- sub("^.* ", "", edaC$Authority)
# Separate factor for plots; do not change original Stage codes.
edaC$StageFactor <- factor(edaC$Stage, levels = 0:4)

# Create output subdirectories
dir.create(figdir, recursive = TRUE, showWarnings = FALSE)
dir.create(tabledir, recursive = TRUE, showWarnings = FALSE)
cat("Team C input:", input_file, "\n")
cat("Number of authorities:", nrow(edaC), "\n")
cat("Output directory:", normalizePath(outdir), "\n")

varsC <- c("Smoking", "C02", "Participation", "Belonging", "Overall")
predsC <- c("Smoking", "C02", "Participation", "Belonging")
labsC <- c(
  Smoking = "Four-week quitters per 100,000 residents",
  C02 = "CO2 usage reduction over five years (%)",
  Participation = "Civic participation (%)",
  Belonging = "Strong local belonging (%)",
  Overall = "Overall satisfaction (%)"
)

save_figure <- function(plot_object, kind, variable) {
  filename <- file.path(
    figdir,
    paste0("C_", kind, "_", variable, "_", date_tag, ".png")
  )
  ggsave(filename, plot = plot_object, width = 8, height = 5,
         units = "in", dpi = 300)
  cat("Saved:", filename, "\n")
}

# Sample adjusted skewness (kept from Team C's original work).
# Return NA for a tiny sample or zero variance.
skew_adjusted <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L || sd(x) == 0) return(NA_real_)
  m <- mean(x)
  g1 <- mean((x - m)^3) / (mean((x - m)^2)^1.5)
  g1 * sqrt(n * (n - 1)) / (n - 2)
}

# ============================================================
# STEP 1 — Descriptive Statistics and Missingness
# ============================================================

summaryC <- do.call(rbind, lapply(varsC, function(var) {
  x <- edaC[[var]]
  valid <- x[is.finite(x)]
  if (length(valid) == 0L) stop(paste("No valid values in", var))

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

summaryC_display <- summaryC
numeric_cols <- setdiff(names(summaryC_display),
                        c("Variable", "ValidN", "Missing"))
summaryC_display[numeric_cols] <- lapply(
  summaryC_display[numeric_cols], round, digits = 2
)
print(summaryC_display, row.names = FALSE)
write.csv(
  summaryC_display,
  file.path(tabledir, paste0("C_summary_", date_tag, ".csv")),
  row.names = FALSE
)

# Verify the existing C02 missingness; do not impute missing observations.
cat("Authorities missing C02:\n")
print(edaC$Authority[is.na(edaC$C02)])

# ============================================================
# STEP 2 — Distributions (One Saved Figure per Variable)
# ============================================================

for (var in varsC) {
  valid <- edaC[[var]][is.finite(edaC[[var]])]
  plot_data <- data.frame(Value = valid)
  reference_lines <- data.frame(
    Line = c("Mean", "Median"),
    Value = c(mean(valid), median(valid))
  )

  # Density-scale histogram, as in Team C's original code.
  # The coloured reference lines are identified by the legend.
  p_hist <- ggplot(plot_data, aes(x = Value)) +
    geom_histogram(aes(y = after_stat(density)), bins = 25,
                   fill = "grey85", colour = "white") +
    geom_density(colour = "grey30", linewidth = 0.8) +
    geom_vline(data = reference_lines,
               aes(xintercept = Value, colour = Line, linetype = Line),
               inherit.aes = FALSE, linewidth = 0.9) +
    scale_colour_manual(values = c(Mean = "#D55E00", Median = "#0072B2")) +
    scale_linetype_manual(values = c(Mean = "solid", Median = "dashed")) +
    labs(title = paste("Distribution of", var),
         x = unname(labsC[[var]]), y = "Density",
         caption = paste0("Non-missing authorities: ", length(valid))) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
  save_figure(p_hist, "hist", var)

  # One variable per boxplot, avoiding the cramped original 1 x 5 layout.
  # Boxplot whiskers use Tukey hinges; the shared QA file is the official
  # 1.5 x quantile-IQR review list for Team A/E.
  p_box <- ggplot(plot_data, aes(x = "", y = Value)) +
    geom_boxplot(fill = "#56B4E9", colour = "grey30") +
    labs(title = paste("Boxplot of", var),
         x = NULL, y = unname(labsC[[var]]),
         caption = "Boxplot points are exploratory; refer to Team A's IQR flags.") +
    theme_minimal(base_size = 14)
  save_figure(p_box, "box", var)
}

# ============================================================
# STEP 3 — Exploratory Associations with Overall
# ============================================================
# These are bivariate associations, NOT adjusted regression effects.

corC <- do.call(rbind, lapply(predsC, function(var) {
  keep <- complete.cases(edaC[, c(var, "Overall")])
  pairs <- edaC[keep, c(var, "Overall"), drop = FALSE]
  stopifnot(nrow(pairs) >= 3L)

  ct <- cor.test(pairs[[var]], pairs$Overall, method = "pearson")
  r <- unname(ct$estimate)

  # Keep both the original straight-line fit and LOWESS visual guide.
  smoother <- lowess(pairs[[var]], pairs$Overall)
  lowess_data <- data.frame(Value = smoother$x, Overall = smoother$y)

  p_scatter <- ggplot(pairs, aes(x = .data[[var]], y = Overall)) +
    geom_point(colour = "#0072B2", alpha = 0.55, size = 1.7) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                colour = "#D55E00", linewidth = 0.9) +
    geom_line(data = lowess_data,
              aes(x = Value, y = Overall), inherit.aes = FALSE,
              colour = "#009E73", linetype = "dashed", linewidth = 0.9) +
    labs(title = sprintf("Overall vs %s (Pearson r = %.2f)", var, r),
         x = unname(labsC[[var]]), y = unname(labsC[["Overall"]]),
         caption = paste0("N = ", nrow(pairs),
                          "; orange = linear fit; green dashed = LOWESS. Exploratory only.")) +
    theme_minimal(base_size = 14)
  save_figure(p_scatter, "scatter", var)

  data.frame(Variable = var, ValidN = nrow(pairs),
             Pearson_r = r, P_value = ct$p.value)
}))

# Round only numeric columns; Variable is text and must not be passed to signif().
corC_display <- corC
corC_display$Pearson_r <- signif(corC_display$Pearson_r, 3)
corC_display$P_value <- signif(corC_display$P_value, 3)
print(corC_display, row.names = FALSE)
write.csv(corC, file.path(tabledir, paste0("C_correlations_", date_tag, ".csv")),
          row.names = FALSE)

# ============================================================
# STEP 4 — Stage Frequencies and Overall by Stage
# ============================================================

stage_freq <- data.frame(
  Stage = 0:4,
  N = as.integer(table(edaC$StageFactor))
)
stage_freq$Percent <- round(100 * stage_freq$N / nrow(edaC), 1)
print(stage_freq, row.names = FALSE)
write.csv(stage_freq,
          file.path(tabledir, paste0("C_stage_frequency_", date_tag, ".csv")),
          row.names = FALSE)

# Retain Stage 4 in the frequency plot even though the raw data has no Stage 4.
p_stage_bar <- ggplot(stage_freq, aes(x = factor(Stage, levels = 0:4), y = N)) +
  geom_col(fill = "#0072B2") +
  labs(title = "Climate Adaptation Stages",
       x = "Adaptation stage", y = "Number of authorities") +
  theme_minimal(base_size = 14)
save_figure(p_stage_bar, "stage", "frequency")

# Each observed Stage is summarised separately; missing Overall values are
# excluded from that variable alone.
observed_stages <- sort(unique(edaC$Stage[!is.na(edaC$Stage)]))
stageC <- do.call(rbind, lapply(observed_stages, function(stage_value) {
  y <- edaC$Overall[edaC$Stage == stage_value]
  y <- y[is.finite(y)]
  data.frame(Stage = stage_value, ValidN = length(y),
             Mean = mean(y), Median = median(y),
             SD = if (length(y) > 1L) sd(y) else NA_real_)
}))
print(stageC, row.names = FALSE)
write.csv(stageC,
          file.path(tabledir, paste0("C_stage_overall_summary_", date_tag, ".csv")),
          row.names = FALSE)

# Omit empty factor levels from the Stage-by-Overall boxplot.
box_data <- edaC[!is.na(edaC$Stage) & !is.na(edaC$Overall), ]
box_data$StageObserved <- droplevels(box_data$StageFactor)
stageC$StageObserved <- factor(stageC$Stage,
                              levels = levels(box_data$StageObserved))

p_stage_box <- ggplot(box_data,
                      aes(x = StageObserved, y = Overall)) +
  geom_boxplot(fill = "#56B4E9", colour = "grey30") +
  geom_point(data = stageC,
             aes(x = StageObserved, y = Mean), inherit.aes = FALSE,
             colour = "#D55E00", shape = 18, size = 3) +
  scale_x_discrete(labels = setNames(
    paste0(stageC$Stage, "\n(n=", stageC$ValidN, ")"),
    as.character(stageC$Stage)
  )) +
  labs(title = "Overall Satisfaction by Climate Adaptation Stage",
       x = "Adaptation stage", y = unname(labsC[["Overall"]]),
       caption = "Orange diamonds indicate group means. Stage 4 is not observed.") +
  theme_minimal(base_size = 14)
save_figure(p_stage_box, "stage", "overall_box")

# ============================================================
# STEP 5 — Other Variables by Stage (Variable-Specific N)
# ============================================================
# Avoid aggregate(cbind(...) ~ Stage), which drops an entire row when ANY
# listed outcome is missing. Each variable below uses its own valid values.

stage_vars <- c("Smoking", "C02", "Participation", "Belonging")
byStage <- do.call(rbind, lapply(stage_vars, function(var) {
  do.call(rbind, lapply(observed_stages, function(stage_value) {
    x <- edaC[[var]][edaC$Stage == stage_value]
    valid <- x[is.finite(x)]
    data.frame(Stage = stage_value, Variable = var,
               ValidN = length(valid),
               Mean = if (length(valid) > 0L) mean(valid) else NA_real_)
  }))
}))
print(byStage, row.names = FALSE)
write.csv(byStage,
          file.path(tabledir, paste0("C_means_by_stage_", date_tag, ".csv")),
          row.names = FALSE)

# ============================================================
# STEP 6 — Shared QA Flags (Do Not Reclassify or Delete Rows)
# ============================================================

# Reference Team A's validated outlier list
qa_flag_file <- file.path(
  "QA", "A_IQR_flags_1122.csv"
)
if (file.exists(qa_flag_file)) {
  qa_flags <- read.csv(qa_flag_file, stringsAsFactors = FALSE)
  stopifnot(all(c("Authority", "Variable", "Value") %in% names(qa_flags)))
  teamC_flags <- qa_flags[qa_flags$Variable %in% varsC, , drop = FALSE]
  cat("Team C variable-level QA flags:", nrow(teamC_flags), "\n")
  write.csv(teamC_flags,
            file.path(tabledir, paste0("C_QA_flag_reference_", date_tag, ".csv")),
            row.names = FALSE)
} else {
  message("Team A's IQR review CSV not found; no new outlier flags generated.")
}

# ============================================================
# STEP 7 — Optional Exploratory Checks (OFF by Default)
# ============================================================
# Discuss the purpose and assumptions with the team before reporting any
# ANOVA, Kruskal-Wallis, or authority-type comparisons as findings.

if (run_optional_tests) {
  cat("\nOPTIONAL: Stage-by-authority-type table\n")
  print(table(edaC$StageFactor, edaC$Type))

  cat("\nOPTIONAL: One-way ANOVA (assumptions require review)\n")
  print(summary(aov(Overall ~ StageFactor, data = edaC)))

  cat("\nOPTIONAL: Kruskal-Wallis test (distribution interpretation)\n")
  print(kruskal.test(Overall ~ StageFactor, data = edaC))
}

# ============================================================
# STEP 8 — Output Check
# ============================================================


# ============================================================
# STEP 8 — Output Check
# ============================================================

# List all files in the output subdirectories
saved_files <- list.files(
  outdir,
  recursive = TRUE,
  full.names = FALSE
)

# Count PNG figures and CSV tables separately
n_figures <- length(
  list.files(figdir, pattern = "\\.png$")
)

n_tables <- length(
  list.files(tabledir, pattern = "\\.csv$")
)

cat("\nFigures saved:", n_figures, "\n")
cat("Tables saved:", n_tables, "\n")
cat("Total files:", length(saved_files), "\n")

print(saved_files)

cat("Reminder: Review saved PNG figures visually before sharing.\n")
