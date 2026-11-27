# Team E: residual diagnostics for the agreed main model (Model C)
# Run this script from the project root.
# Updated 27 November 2026: the main model changed from Model A to Model C,
# so the model now comes from Team D's D_final_model.R instead of being refitted here.

source("Team_Outputs/TeamD/Scripts/D_final_model.R")   # creates final_model and model_df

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
cat("Model C sample size:", nrow(model_df), "\n")
cat("Model C adjusted R-squared:", summary(final_model)$adj.r.squared, "\n")
