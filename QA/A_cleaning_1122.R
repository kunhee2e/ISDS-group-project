
# ============================================================
# ISDS Group Mini-Project 2026
# Data Cleaning and Quality Assurance
# Group6 — Jewoo - 22 November 2026
# ============================================================


# ============================================================
# STEP 1 — Data Import & Structure
# ============================================================

# 1.1 Read the original dataset
raw <- read.csv("Data/Project2026data.csv")

# 1.2 Create a working copy
# Keep the original dataset unchanged
clean <- raw

# 1.3 Inspect dimensions, names, types, and summary
dim(raw)
names(raw)
str(raw)
summary(raw)


# ============================================================
# STEP 2 — Missing Value Audit
# ============================================================

# 2.1 Count missing values by variable
missing_counts <- colSums(is.na(raw))
print(missing_counts)

# Count total missing cells
sum(is.na(raw))

# Count authorities with at least one missing value
sum(rowSums(is.na(raw)) > 0)

# 2.2 Identify authorities with missing values
missing_vars <- names(missing_counts)[missing_counts > 0]

for (var in missing_vars) {
  
  cat("\nMissing values in:", var, "\n")
  
  print(
    raw[
      is.na(raw[[var]]),
      c("Authority", var),
      drop = FALSE
    ]
  )
}

# 2.3 Missing-value treatment
# Proposed: Retain missing values as NA
# Do not delete rows or impute values at this stage
# Final regression treatment requires team agreement


# ============================================================
# STEP 3 — Data Validation
# ============================================================

# 3.1 Check percentage variables (0–100)

percentage_vars <- c(
  "Litter", "ASU", "ASB",
  "Participation", "Belonging", "Overall"
)

# Store the number of invalid values
range_counts <- setNames(
  integer(length(percentage_vars)),
  percentage_vars
)

for (var in percentage_vars) {
  
  x <- raw[[var]]
  
  # Find values outside the valid range
  invalid <- which(
    !is.na(x) & (x < 0 | x > 100)
  )
  
  range_counts[var] <- length(invalid)
  
  # Display details only when invalid values exist
  if (length(invalid) > 0) {
    
    cat("\nInvalid percentage values in:", var, "\n")
    
    print(
      raw[invalid, c("Authority", var), drop = FALSE]
    )
  }
}

# Display the validation summary
print(range_counts)


# 3.2 Check non-negative rate variables

rate_vars <- c("SACR", "Hospital", "Smoking")

negative_counts <- setNames(
  integer(length(rate_vars)),
  rate_vars
)

for (var in rate_vars) {
  
  x <- raw[[var]]
  
  # Rates must not be negative
  invalid <- which(x < 0)
  
  negative_counts[var] <- length(invalid)
  
  if (length(invalid) > 0) {
    
    cat("\nNegative values in:", var, "\n")
    
    print(
      raw[invalid, c("Authority", var), drop = FALSE]
    )
  }
}

print(negative_counts)


# 3.3 Check C02 separately
# Negative C02 values may represent increased emissions
# Do not automatically treat negative values as errors

sum(raw$C02 < 0, na.rm = TRUE)

raw[
  which(raw$C02 < 0),
  c("Authority", "C02")
]


# 3.4 Check Stage categories
# Valid values are integers from 0 to 4

table(raw$Stage, useNA = "ifany")

invalid_stage <- which(!(raw$Stage %in% 0:4))

length(invalid_stage)

raw[
  invalid_stage,
  c("Authority", "Stage"),
  drop = FALSE
]

# Keep Stage as originally coded in the shared CSV
# Stage encoding for regression will be decided by Team D


# 3.5 Check duplicate authority names

sum(duplicated(raw$Authority))

# Check fully duplicated rows
sum(duplicated(raw))

# Check leading or trailing spaces in authority names
which(raw$Authority != trimws(raw$Authority))

# Check blank authority names
which(trimws(raw$Authority) == "")


# ============================================================
# STEP 4 — IQR Outlier Screening
# ============================================================

# 4.1 Select numerical variables for IQR screening
# Authority and Stage are excluded

variables <- c(
  "SACR", "Litter", "Hospital", "Smoking",
  "C02", "ASU", "ASB", "Participation",
  "Belonging", "Overall"
)


# 4.2 Create an empty outlier review table

flagged_data <- data.frame(
  Authority = character(),
  Variable = character(),
  Value = numeric(),
  LowerFence = numeric(),
  UpperFence = numeric(),
  Status = character()
)


# 4.3 Create an empty summary table

iqr_summary <- data.frame(
  Variable = character(),
  ValidN = integer(),
  LowerFence = numeric(),
  UpperFence = numeric(),
  Flagged = integer()
)


# 4.4 Screen each variable using the 1.5 × IQR rule

for (var in variables) {
  
  # Select the current variable
  x <- raw[[var]]
  
  # Calculate quartiles and IQR
  q <- quantile(
    x, c(0.25, 0.75), na.rm = TRUE
  )
  
  iqr_value <- IQR(x, na.rm = TRUE)
  
  # Calculate lower and upper fences
  lower <- unname(q[1] - 1.5 * iqr_value)
  upper <- unname(q[2] + 1.5 * iqr_value)
  
  # Identify outlier candidates
  flag <- which(x < lower | x > upper)
  
  # Record the summary for this variable
  iqr_summary <- rbind(
    iqr_summary,
    data.frame(
      Variable = var,
      ValidN = sum(!is.na(x)),
      LowerFence = lower,
      UpperFence = upper,
      Flagged = length(flag)
    )
  )
  
  # Add flagged observations to the review table
  if (length(flag) > 0) {
    
    new_rows <- data.frame(
      Authority = raw$Authority[flag],
      Variable = rep(var, length(flag)),
      Value = x[flag],
      LowerFence = rep(lower, length(flag)),
      UpperFence = rep(upper, length(flag)),
      Status = rep("Review", length(flag))
    )
    
    flagged_data <- rbind(flagged_data, new_rows)
  }
}


# 4.5 Review the results

print(iqr_summary)

# Total number of variable-level flags
nrow(flagged_data)

# Number of distinct authorities with flags
length(unique(flagged_data$Authority))

# Check consistency between the two tables
sum(iqr_summary$Flagged) == nrow(flagged_data)

# Inspect all flagged observations (only when run interactively)
if (interactive()) View(flagged_data)


# 4.6 Export the review table for Team E
# This does not modify the source dataset

write.csv(
  flagged_data,
  "QA/A_IQR_flags_1122.csv",
  row.names = FALSE
)


# ============================================================
# STEP 5 — Cleaning Decisions
# ============================================================

# 5.1 Proposed treatment:
# - Keep all 318 authorities
# - Retain missing values as NA
# - Do not automatically remove IQR outliers
# - Preserve negative C02 values
# - Keep Stage codes unchanged
# - Document any confirmed corrections before applying them

# 5.2 Check whether the working copy has changed
identical(raw, clean)

# 5.3 Check dimensions and missing values
dim(clean)
colSums(is.na(clean))

# Final decisions regarding regression exclusions,
# Stage encoding, and influential observations
# require discussion with Teams D and E


# ============================================================
# STEP 6 — Export & Revalidation
# ============================================================

# Run this step after confirming cleaning decisions

# 6.1 Export the shared dataset
write.csv(
  clean,
  "Data/data_clean.csv",
  row.names = FALSE,
  na = ""
)

# 6.2 Re-import the exported dataset
check <- read.csv("Data/data_clean.csv")

# 6.3 Validate the exported data
dim(check)
names(check)
str(check)
colSums(is.na(check))

# 6.4 Compare the working and exported datasets
all.equal(clean, check)

# 6.5 Verify that the required output files exist
file.exists("Data/data_clean.csv")
file.exists("QA/A_IQR_flags_1122.csv")
