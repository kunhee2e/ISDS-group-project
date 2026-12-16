# Group 6 report figures (base R plus car and sandwich)
# Run from the project root; writes the PDF figures used in the report to Report/figures/.
# File names and report figure numbers:
#   fig0_overall_hist = Figure 1    fig1_asb_overall = Figure 2    fig2_effects = Figure 3
#   fig3_diagnostics  = Figure 4    figA1_histograms = Figure 5    figA2_type       = Figure 6
#   figA3_avplots     = Figure 7
dir.create("Report/figures", showWarnings = FALSE)
df <- read.csv("Data/Project2026data.csv", stringsAsFactors = FALSE)
df$Type <- sub(".* ", "", df$Authority)
cand <- c("SACR","Litter","Hospital","Smoking","C02","Stage","ASU","ASB","Participation","Belonging")
M <- df[complete.cases(df[, c(cand, "Overall")]) & df$Type != "CC", ]
fm <- lm(Overall ~ ASB + Hospital + Participation, data = M)
blue <- "#0072B2"; orange <- "#D55E00"; grey <- "grey40"
hy <- function(x) gsub("-", "\uad", x, fixed = TRUE)   # pdf() draws "-" in text as a minus sign; use a true hyphen

# Figure 2: ASB vs Overall (Section 2.2)
pdf("Report/figures/fig1_asb_overall.pdf", width = 6.5, height = 3.6)
par(mar = c(4.2, 4.2, 1, 1))
plot(M$ASB, M$Overall, pch = 16, col = adjustcolor(blue, 0.55), cex = 0.8,
     xlab = hy("Residents who perceive anti-social behaviour as high (%)"),
     ylab = "Residents satisfied with their area (%)", las = 1)
abline(lm(Overall ~ ASB, data = M), col = orange, lwd = 2)
th <- M$Authority == "Tower Hamlets LB"
text(M$ASB[th], M$Overall[th], "Tower Hamlets", pos = 3, cex = 0.75, col = grey)
legend("topright", c("One local authority (288 in total)", hy("Straight-line trend")),
       pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 2), col = c(blue, orange), bty = "n", cex = 0.8)
dev.off()

# Figure 3: typical-difference effects with 95% CI (Sections 2.2 to 2.4)
library(sandwich); se3 <- sqrt(diag(vcovHC(fm, type = "HC3")))   # White's (HC3) robust SEs
ci <- (coef(fm) + outer(se3, c(-1, 1)) * qt(0.975, df.residual(fm)))[-1, ]
iq <- sapply(M[, c("ASB", "Hospital", "Participation")], IQR)
q <- sapply(M[, c("ASB", "Hospital", "Participation")], quantile, c(.25, .75))   # lower and upper quartiles
eff <- data.frame(lab = hy(c(sprintf("Perceived anti-social behaviour\n(%.1f%% vs %.1f%% of residents)", q[1, "ASB"], q[2, "ASB"]),
                          sprintf("Alcohol-related hospital admissions\n(%s vs %s per 100,000)",
                                  format(round(q[1, "Hospital"]), big.mark = ","), format(round(q[2, "Hospital"]), big.mark = ",")),
                          sprintf("Civic participation\n(%.1f%% vs %.1f%% of residents)", q[1, "Participation"], q[2, "Participation"]))),
                  est = coef(fm)[-1] * iq, lo = ci[, 1] * iq, hi = ci[, 2] * iq)
eff <- eff[c(2, 3, 1), ]
pdf("Report/figures/fig2_effects.pdf", width = 6.5, height = 2.9)
par(mar = c(4.2, 15, 1, 1.5))
y <- 1:3
plot(eff$est, y, xlim = c(-10.5, 2), ylim = c(0.5, 3.5), pch = 16, yaxt = "n",
     col = ifelse(eff$est < 0, orange, blue), cex = 1.3, las = 1,
     xlab = "Difference in satisfaction (percentage points)", ylab = "")
segments(eff$lo, y, eff$hi, y, lwd = 2, col = ifelse(eff$est < 0, orange, blue))
abline(v = 0, lty = 2, col = grey)
axis(2, at = y, labels = eff$lab, las = 1, cex.axis = 0.8, tick = FALSE)
text(eff$est, y, sprintf("%+.1f", eff$est), pos = 3, cex = 0.8)
dev.off()

# Figure 4: diagnostics 2x2 (Section 3.6)
pdf("Report/figures/fig3_diagnostics.pdf", width = 7, height = 5.6)
par(mfrow = c(2, 2), mar = c(4, 4, 2.2, 1))
caps <- as.list(hy(c("Residuals vs fitted", "Normal Q-Q", "Scale-location", "Cook's distance", "", "")))
ids <- sub(" (LB|UA|MD|DC)$", "", M$Authority)
plot(fm, which = 1, sub.caption = "", caption = caps, id.n = 2,
     labels.id = ids)
plot(fm, which = 2, sub.caption = "", caption = caps, id.n = 1,   # one label, so it does not cover the lowest points
     labels.id = ids)
plot(fm, which = 3, sub.caption = "", caption = caps, id.n = 2,
     labels.id = ids)
plot(fm, which = 4, sub.caption = "", caption = caps, id.n = 2,
     labels.id = ids)
dev.off()

# Figure 5: histograms of all numeric variables, 318 authorities (Appendix B)
pdf("Report/figures/figA1_histograms.pdf", width = 7, height = 4.6)
par(mfrow = c(2, 5), mar = c(4, 3, 2, 0.5), oma = c(0, 1.6, 0, 0))
labs <- c(SACR = "per 1,000", Litter = "%", Hospital = "per 100,000", Smoking = "per 100,000",
          C02 = "% reduction", ASU = "%", ASB = "%", Participation = "%", Belonging = "%", Overall = "%")
brk <- list(C02 = seq(-15, 47.5, 2.5), ASU = seq(16, 56, 2))   # narrower bins where extreme values squash the rest
for (v in names(labs)) hist(df[[v]], breaks = if (v %in% names(brk)) brk[[v]] else "Sturges",
                            main = v, xlab = labs[v], col = "grey85", border = "white", ylab = "", cex.main = 0.9)
mtext("Number of authorities", side = 2, outer = TRUE, line = 0.4, cex = 0.8)
dev.off()

# Figure 6: residuals by authority type (Appendix B)
pdf("Report/figures/figA2_type.pdf", width = 6.5, height = 2.8)
par(mar = c(4, 4.2, 1, 1))
nt <- table(M$Type)
boxplot(resid(fm) ~ factor(M$Type, labels = sprintf("%s\n(n = %d)", c("District Council", "London Borough",
        "Metropolitan District", "Unitary Authority"), nt)),
        col = "grey85", las = 1, ylab = "Residual (percentage points)", xlab = "", cex.axis = 0.75)
abline(h = 0, lty = 2, col = grey)
dev.off()

# Figure 1: distribution of Overall (Section 2.1)
pdf("Report/figures/fig0_overall_hist.pdf", width = 6.5, height = 2.5)
par(mar = c(4.2, 4.2, 0.8, 1))
hist(df$Overall, breaks = seq(54, 96, 2), col = adjustcolor(blue, 0.6), border = "white", las = 1,
     main = "", xlab = "Residents satisfied with their area (%)", ylab = "Number of authorities")
abline(v = mean(df$Overall), col = orange, lwd = 2, lty = 2)
legend("topleft", sprintf("Average across 318 authorities: %.1f%%", mean(df$Overall)),
       lty = 2, lwd = 2, col = orange, bty = "n", cex = 0.8)
dev.off()

# Figure 7: added-variable plots for the final model (Appendix B)
suppressMessages(library(car))
pdf("Report/figures/figA3_avplots.pdf", width = 7, height = 2.6)
par(mfrow = c(1, 3), mar = c(4.2, 4.2, 2, 0.8))
# labels placed by hand (label x, label y, horizontal alignment) so that they do not cover points or the line
lab <- list(ASB = list("Tower Hamlets LB" = c(26, -4, 1)),
            Hospital = list("Tower Hamlets LB" = c(-560, 10.4, 0), "Newcastle upon Tyne MD" = c(1060, 7, 1)),
            Participation = list("Tower Hamlets LB" = c(8.2, 11.3, 1), "City of London LB" = c(10.8, -4.5, 1)))
for (v in c("ASB", "Hospital", "Participation")) {
  avPlot(fm, v, id = FALSE, col = adjustcolor(blue, 0.6), col.lines = orange, pch = 16, cex = 0.6,
         main = v, xlab = paste(v, "| others"), ylab = "Overall | others", grid = FALSE)
  o <- setdiff(c("ASB", "Hospital", "Participation"), v)
  x <- resid(lm(reformulate(o, v), data = M)); y <- resid(lm(reformulate(o, "Overall"), data = M))
  for (a in names(lab[[v]])) { i <- which(M$Authority == a); L <- lab[[v]][[a]]
    if (abs(L[2] - y[i]) > 1) segments(x[i], y[i], L[1], L[2] - sign(L[2] - y[i]) * 0.4, col = grey, lwd = 0.6)
    text(L[1], L[2], sub(" (LB|UA|MD|DC)$", "", a), adj = c(L[3], 0.5), cex = 0.7, col = grey) }
}
dev.off()
