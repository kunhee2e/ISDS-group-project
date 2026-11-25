# Team E: Model A residual diagnostics
# Run this script from the project root.

df <- read.csv("Data/data_clean.csv")

# Use D's complete-case sample and final four-predictor model.
model_df <- df[complete.cases(df[, c("SACR", "Litter", "Hospital", "Smoking",
                                    "C02", "Stage", "ASU", "ASB",
                                    "Participation", "Belonging", "Overall")]), ]
final_model <- lm(Overall ~ Hospital + Smoking + ASB + Participation,
                  data = model_df)

# Save each standard diagnostic plot covered in the Week 6 workshop.
png("Team_Outputs/TeamE/Outputs/Figures/E_residual_fitted_1125.png",
    width = 8, height = 5, units = "in", res = 300)
plot(final_model, which = 1)
dev.off()

png("Team_Outputs/TeamE/Outputs/Figures/E_normal_qq_1125.png",
    width = 8, height = 5, units = "in", res = 300)
plot(final_model, which = 2)
dev.off()

png("Team_Outputs/TeamE/Outputs/Figures/E_scale_location_1125.png",
    width = 8, height = 5, units = "in", res = 300)
plot(final_model, which = 3)
dev.off()

# which = 4 gives Cook's distance; which = 5 gives Residuals vs Leverage.
png("Team_Outputs/TeamE/Outputs/Figures/E_cooks_distance_1125.png",
    width = 8, height = 5, units = "in", res = 300)
plot(final_model, which = 4)
dev.off()

# Check the sample size and adjusted R-squared against D's model output.
cat("Model A sample size:", nrow(model_df), "\n")
cat("Model A adjusted R-squared:", summary(final_model)$adj.r.squared, "\n")
