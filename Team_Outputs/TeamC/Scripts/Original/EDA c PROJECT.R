rm(list = ls())
council <- read.csv(file.choose(), stringsAsFactors = FALSE)
council$Type <- sapply(strsplit(council$Authority, " "), function(x) tail(x, 1))
drop_cc <- FALSE
edaC <- if (drop_cc) subset(council, Type != "CC") else council
varsC <- c("Smoking", "C02", "Participation", "Belonging", "Overall")
labsC <- c(Smoking       = "Smoking quitters per 10,000 smokers",C02= "CO2 reduction (%)",
           Participation = "Civic participation (%)",
           Belonging     = "Sense of belonging (%)",
           Overall       = "Satisfied with local area (%)")
skew <- function(x) {
  x <- x[!is.na(x)]; n <- length(x); m <- mean(x)
  g1 <- mean((x - m)^3) / mean((x - m)^2)^1.5
  g1 * sqrt(n * (n - 1)) / (n - 2)
}
summaryC <- t(sapply(edaC[, varsC], function(x) c(
  n      = sum(!is.na(x)),
  NAs    = sum(is.na(x)),
  mean   = mean(x, na.rm = TRUE),
  sd     = sd(x, na.rm = TRUE),
  min    = min(x, na.rm = TRUE),
  Q1     = unname(quantile(x, 0.25, na.rm = TRUE)),
  median = median(x, na.rm = TRUE),
  Q3     = unname(quantile(x, 0.75, na.rm = TRUE)),
  max    = max(x, na.rm = TRUE),
  skew   = skew(x))))
round(summaryC, 2)
edaC$Authority[is.na(edaC$C02)]
table(edaC$Stage)
round(prop.table(table(edaC$Stage)) * 100, 1)
par(mfrow = c(2, 3), mar = c(4.5, 4, 3, 1))
for (v in varsC) {
  x <- edaC[[v]][!is.na(edaC[[v]])]
  hist(x, breaks = 25, freq = FALSE, col = "grey85", border = "white", main = v, xlab = labsC[v])
  lines(density(x), lwd = 1.5)
  abline(v = mean(x), col = "red", lwd = 1.5)
  abline(v = median(x), col = "blue", lwd = 1.5, lty = 2)
}
barplot(table(edaC$Stage), col = "grey70", main = "Stage",
        xlab = "Climate-adaptation stage", ylab = "Number of authorities")
par(mfrow = c(1, 1))
par(mfrow = c(1, 5), mar = c(2, 4, 3, 1))
for (v in varsC) {
  boxplot(edaC[[v]], main = v, col = "grey85", ylab = labsC[v])
}
par(mfrow = c(1, 1))
outliersC <- lapply(varsC, function(v) {
  out <- boxplot.stats(edaC[[v]])$out
  ext <- boxplot.stats(edaC[[v]], coef = 3)$out
  rows <- edaC[edaC[[v]] %in% out, c("Authority", v)]
  rows$extreme <- rows[[v]] %in% ext
  rows[order(rows[[v]]), ]
})
names(outliersC) <- varsC
outliersC
length(unique(edaC$Smoking))
edaC[edaC$Smoking == 625, c("Authority", "Smoking")]
predsC <- c("Smoking", "C02", "Participation", "Belonging")
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
for (v in predsC) {
  ok <- !is.na(edaC[[v]])
  r  <- cor(edaC[[v]][ok], edaC$Overall[ok])
  plot(edaC[[v]], edaC$Overall, pch = 20, col = rgb(0, 0, 0, 0.5),
       xlab = labsC[v], ylab = labsC["Overall"],
       main = sprintf("Overall vs %s (r = %.2f)", v, r))
  abline(lm(edaC$Overall ~ edaC[[v]]), col = "red", lwd = 1.5)
  lines(lowess(edaC[[v]][ok], edaC$Overall[ok]), col = "blue", lty = 2)
}
par(mfrow = c(1, 1))
corC <- t(sapply(predsC, function(v) {
  ct <- cor.test(edaC[[v]], edaC$Overall)
  c(r = unname(ct$estimate), p = ct$p.value, n = sum(!is.na(edaC[[v]])))
}))
signif(corC, 3)
edaC$Stage <- factor(edaC$Stage)
stageC <- aggregate(Overall ~ Stage, data = edaC, FUN = function(x)
  c(n = length(x), mean = mean(x), median = median(x), sd = sd(x)))
stageC <- do.call(data.frame, stageC)
names(stageC) <- c("Stage", "n", "mean", "median", "sd")
round(stageC[, -1], 2)
bp <- boxplot(Overall ~ Stage, data = edaC, col = "grey85",
              xlab = "Climate-adaptation stage", ylab = labsC["Overall"],
              main = "Overall satisfaction by Stage")
points(1:nlevels(edaC$Stage), stageC$mean, pch = 18, col = "red", cex = 1.4)
mtext(paste0("n = ", bp$n), side = 1, line = 2, at = 1:nlevels(edaC$Stage), cex = 0.8)
summary(aov(Overall ~ Stage, data = edaC))
kruskal.test(Overall ~ Stage, data = edaC)
table(edaC$Stage, edaC$Type)
byStage <- aggregate(cbind(Smoking, C02, Participation, Belonging) ~ Stage,
                     data = edaC, FUN = mean)
byStage[, -1] <- round(byStage[, -1], 2)
byStage