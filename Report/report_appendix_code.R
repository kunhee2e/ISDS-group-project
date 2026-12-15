# ISDS Group 6: annotated analysis code (reproduces every number in Sections 1-3)
# Run from the project root (open ISDS_MiniProj.Rproj); identical to Appendix A except for the data path
library(car)        # vif(), avPlots()
library(lmtest)     # bptest(), coeftest()
library(sandwich)   # vcovHC() for HC3 robust standard errors

# Data: 318 authorities, 12 variables
df <- read.csv("Data/Project2026data.csv", stringsAsFactors = FALSE)
dim(df)                                        # 318 authorities, 12 variables
df$Type <- sub(".* ", "", df$Authority)        # CC, DC, LB, MD or UA from the name
num <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "ASU", "ASB",
         "Participation", "Belonging", "Overall")
colSums(is.na(df)); df$Authority[!complete.cases(df[num])]   # 21 cells, 19 rows
table(df$Type); table(df$Stage)                # types; Stage 35, 138, 134, 11
pct <- c("Litter", "ASU", "ASB", "Participation", "Belonging", "Overall")
all(df[pct] >= 0 & df[pct] <= 100, na.rm = TRUE); all(df$Stage %in% 0:4)   # validity
range(df$C02, na.rm = TRUE)                    # % change, so negatives are valid
round(t(sapply(df[num], function(x) c(n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE),
  sd = sd(x, na.rm = TRUE), quantile(x, c(0, .5, 1), na.rm = TRUE),
  r = cor(x, df$Overall, use = "complete.obs")))), 2)        # Table 2
quantile(df$Overall, c(.1, .9))                # 71.0 and 89.3 (Section 2.1)
with(df, mean((Overall - mean(Overall))^3) / sd(Overall)^3)   # skewness -0.63

# Outlier screen (1.5 x IQR, Table 4); flagged values were all retained
flag <- function(v, k = 1.5) { x <- df[[v]]; q <- quantile(x, c(.25, .75), na.rm = TRUE)
  o <- which(x < q[1] - k * diff(q) | x > q[2] + k * diff(q)); df[o, c("Authority", v)] }
sapply(num, function(v) nrow(flag(v)))         # counts in Table 4
lapply(setNames(num, num), flag); nrow(flag("C02", k = 3))   # examples; C02 11
london <- grepl("City of London", df$Authority)
cor(df$ASU[!london], df$Overall[!london])     # 0.07 without City of London

# Smoking is shared across wider health areas (Section 3.4)
shared <- function(d) { t <- table(d$Smoking); sum(d$Smoking %in% as.numeric(names(t)[t > 1])) }
shared(df); shared(df[df$Type != "CC", ])      # 218 of 318, 198 of 291
df[df$Smoking %in% c(725, 354, 357), c("Authority", "Smoking")]   # Hampshire, Surrey

# Model sample: complete cases, County Councils removed
cand <- c("SACR", "Litter", "Hospital", "Smoking", "C02", "Stage", "ASU",
          "ASB", "Participation", "Belonging")
complete <- complete.cases(df[, c(cand, "Overall")])
A <- df[complete, ]; A$Stage <- factor(A$Stage)          # 299 rows (Model A)
M <- A[A$Type != "CC", ]; c(nrow(A), nrow(M))             # 299 and 288 rows
sum(complete.cases(df[c("ASB", "Hospital", "Participation", "Overall")]) &
    df$Type != "CC")                           # 289: Reigate and Banstead DC (kept out)
round(cor(M[, c("ASB", "SACR", "Belonging", "Hospital")]), 2)   # 0.72, -0.63, 0.56
aggregate(cbind(ASB, Overall) ~ Type, data = M, FUN = mean)     # Section 2.2

# Backward elimination with partial F-tests (hc3 = TRUE uses HC3 robust Wald tests instead)
backward <- function(vars, data, hc3 = FALSE) {
  cur <- lm(reformulate(vars, "Overall"), data = data)
  repeat {
    tests <- drop1(cur, test = "F")[-1, ]
    if (hc3) tests[, "Pr(>F)"] <- sapply(rownames(tests), function(v) waldtest(lm(update(formula(cur),
      paste(". ~ . -", v)), data = data), cur, vcov = function(z) vcovHC(z, type = "HC3"))[2, 4])
    worst <- which.max(tests[, "Pr(>F)"])
    if (tests[worst, "Pr(>F)"] < 0.05) return(format(formula(cur)))  # stop: all p < 0.05
    cur <- lm(update(formula(cur), paste(". ~ . -", rownames(tests)[worst])), data = data)
    cat("remove", rownames(tests)[worst], "p =", round(tests[worst, "Pr(>F)"], 3),
        "adj R2 =", round(summary(cur)$adj.r.squared, 4), "\n")   # Table 5
  }
}
full <- lm(reformulate(setdiff(cand, "Smoking"), "Overall"), data = M)
summary(full)                                  # Table 8: full model (Hospital x 100)
backward(setdiff(cand, "Smoking"), M)         # Smoking excluded beforehand
backward(cand, A); backward(cand, M)           # Models A and B keep Smoking (Table 7)
backward(setdiff(cand, "Smoking"), M, hc3 = TRUE)   # same removals with HC3 tests (Section 3.6)
fm <- lm(Overall ~ ASB + Hospital + Participation, data = M)    # final model

# Final model (Table 6)
summary(fm); sd(M$Overall)                     # adj. R2 0.842, sigma 2.93, SD 7.36
summary(lm(Overall ~ ASB, data = M))$r.squared   # 0.832 with ASB alone (Section 3.5)
hc3 <- function(x) vcovHC(x, type = "HC3"); se3 <- sqrt(diag(hc3(fm)))   # White's (HC3) SEs
ci3 <- coef(fm) + outer(se3, c(-1, 1)) * qt(0.975, df.residual(fm)); ci3   # HC3 95% CIs
anova(fm, full); waldtest(fm, full, vcov = hc3, test = "F")   # joint test; HC3 F 1.39, p 0.199
iq <- sapply(M[c("ASB", "Hospital", "Participation")], quantile, c(.25, .75))
iq; coef(fm)[-1] * (iq[2, ] - iq[1, ])         # typical differences (Figure 3)
ci3[-1, ] * (iq[2, ] - iq[1, ])                # their HC3 95% intervals

# Diagnostics (Figure 4)
par(mfrow = c(2, 2)); plot(fm, which = 1:4)
bptest(fm); shapiro.test(resid(fm))            # constant variance, normality
vif(fm); avPlots(fm)                           # VIF; Figure 7
coeftest(fm, vcov = vcovHC(fm, type = "HC3"))  # robust standard errors
cd <- setNames(cooks.distance(fm), M$Authority)
head(sort(cd, decreasing = TRUE), 3)           # Tower Hamlets 0.34
th <- which.max(cd); c(rstudent = rstudent(fm)[[th]], leverage = hatvalues(fm)[[th]])   # 3.56, 0.10
rs <- setNames(rstudent(fm), M$Authority); head(rs[order(-abs(rs))], 2); sum(abs(rs) > 3)  # 1 above 3
ft <- update(fm, . ~ . + Type); anova(fm, ft); waldtest(fm, ft, vcov = hc3, test = "F")  # type

# Sensitivity and robustness (Table 7)
check <- function(m) { d <- m$model; d[] <- lapply(d, function(x) c(scale(x)))
  p <- summary(m)$coefficients[, 4]; h <- coeftest(m, vcov = vcovHC(m, type = "HC3"))[, 4]
  c(round(coef(lm(formula(m), data = d))[-1], 2), p_Hospital = round(p[["Hospital"]], 3),
    HC3_Hospital = round(h[["Hospital"]], 3), p_Participation = round(p[["Participation"]], 3),
    HC3_Participation = round(h[["Participation"]], 3), adj_R2 = round(summary(m)$adj.r.squared, 3)) }
f4 <- Overall ~ ASB + Hospital + Participation + Smoking
check(lm(f4, data = A)); check(lm(f4, data = M)); check(fm)    # A, B, Final
check(update(fm, data = M[M$Authority != "Tower Hamlets LB", ]))   # without TH
sapply(list(A = A, B = M), function(d) { m <- lm(f4, data = d)   # Smoking in Models A and B
  c(p = summary(m)$coefficients["Smoking", 4],                     # 0.031, 0.032
    HC3 = coeftest(m, vcov = vcovHC(m, type = "HC3"))["Smoking", 4]) })   # 0.056, 0.054
coef(update(fm, data = M[M$Authority != "Tower Hamlets LB", ]))  # -0.880, 0.152
