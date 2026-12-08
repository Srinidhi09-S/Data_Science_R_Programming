
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 9 - Ordered and Unordered Factors in Statistical Models
# ============================================================================

# Install and load packages
packages <- c("ggplot2", "MASS", "nnet")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(MASS)
  library(nnet)
})

cat("EXPERIMENT 9 - Ordered and Unordered Factors in Statistical Models\n")
cat("==================================================================\n\n")

# Load diamonds dataset
dm <- as.data.frame(ggplot2::diamonds)

# STEP 1: Inspect and modify factors

cat("[1] Factor columns in diamonds:\n")

for (v in c("cut", "color", "clarity")) {
  cat(sprintf("  %-8s ordered = %s | levels: %s\n",
              v, is.ordered(dm[[v]]),
              paste(levels(dm[[v]]), collapse = " < ")))
}

cut_u <- factor(dm$cut, ordered = FALSE)
cut_u <- relevel(cut_u, ref = "Ideal")

cat("\nUnordered cut levels with Ideal as reference:\n")
print(levels(cut_u))

clarity3 <- dm$clarity

levels(clarity3) <- list(
  Low = c("I1", "SI2", "SI1"),
  Mid = c("VS2", "VS1"),
  High = c("VVS2", "VVS1", "IF")
)

cat("\nClarity collapsed into 3 levels:\n")
print(table(clarity3))

carat_band <- cut(
  dm$carat,
  breaks = c(0, 0.5, 1, 1.5, 2, Inf),
  right = FALSE,
  labels = c("<0.5", "0.5-1", "1-1.5", "1.5-2", "2+")
)

cat("\nCarat weight banded with cut():\n")
print(table(carat_band))

cat("\nMedian price by cut and carat band:\n")
print(tapply(dm$price, list(dm$cut, carat_band), median))

# STEP 2: Model matrix and contrast methods

lv <- data.frame(
  cut = factor(levels(dm$cut),
               levels = levels(dm$cut),
               ordered = TRUE)
)

cat("\n[2] Model matrix for the 5 cut levels\n")

cat("\nPolynomial contrasts:\n")
print(round(model.matrix(~ cut, lv), 3))

cat("\nTreatment contrasts:\n")
print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.treatment")
))

cat("\nSum-to-zero contrasts:\n")
print(model.matrix(
  ~ cut, lv,
  contrasts.arg = list(cut = "contr.sum")
))

# STEP 3: Statistical models using three contrast schemes

form <- log(price) ~ log(carat) + cut + color + clarity

schemes <- list(
  polynomial = "contr.poly",
  treatment = "contr.treatment",
  sum = "contr.sum"
)

fits <- lapply(schemes, function(s) {
  lm(form, data = dm,
     contrasts = list(cut = s, color = s, clarity = s))
})

cat("\n[3] Coefficients for cut under each scheme:\n")

for (s in names(fits)) {
  cf <- coef(fits[[s]])
  cat("\n", s, ":\n")
  print(round(cf[grep("^cut", names(cf))], 4))
}

cat("\nR-squared:\n")
print(sapply(fits, function(f) round(summary(f)$r.squared, 5)))

cat("\nFitted values identical across schemes:",
    isTRUE(all.equal(fitted(fits$polynomial),
                     fitted(fits$treatment))) &&
      isTRUE(all.equal(fitted(fits$treatment),
                       fitted(fits$sum))), "\n")

# STEP 4: Ordinal and multinomial logistic regression

cat("\n[4] Housing survey:",
    sum(housing$Freq), "tenants in",
    nrow(housing), "cells\n")

cat("Sat is ordered:", is.ordered(housing$Sat),
    "| levels:", levels(housing$Sat), "\n")

# Ordinal logistic regression
plr <- polr(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  Hess = TRUE
)

cat("\nOrdinal logistic regression results:\n")
print(summary(plr))

# Odds ratios
or <- exp(cbind(
  OR = coef(plr),
  suppressMessages(confint(plr))
))

cat("\nOdds ratios with 95% confidence intervals:\n")
print(round(or, 3))

# Predicted probabilities
newd <- expand.grid(
  Infl = levels(housing$Infl),
  Type = "Tower",
  Cont = "High"
)

cat("\nPredicted satisfaction probabilities:\n")
print(cbind(
  newd,
  round(predict(plr, newd, type = "probs"), 3)
))

# Multinomial logistic regression
mn <- multinom(
  Sat ~ Infl + Type + Cont,
  weights = Freq,
  data = housing,
  trace = FALSE
)

cat("\nAIC comparison:\n")
cat("Proportional odds:", round(AIC(plr), 2),
    "| Multinomial:", round(AIC(mn), 2), "\n")

cat("\nParameter comparison:\n")
cat("Proportional odds:",
    length(coef(plr)) + length(plr$zeta),
    "| Multinomial:", length(coef(mn)), "\n")

lr <- deviance(plr) - deviance(mn)

dfd <- length(coef(mn)) -
  (length(coef(plr)) + length(plr$zeta))

cat(sprintf(
  "\nLikelihood-ratio test: chi-sq = %.2f, df = %d, p = %.4f\n",
  lr, dfd, pchisq(lr, dfd, lower.tail = FALSE)
))

# STEP 5: Common factor pitfalls

cyl_f <- factor(mtcars$cyl)

cat("\n[5] Pitfall 1 - Numbers stored as a factor:\n")

cat("Levels:", levels(cyl_f), "\n")

cat("Wrong numeric conversion:\n")
print(as.numeric(cyl_f)[1:6])

cat("Correct numeric conversion:\n")
print(as.numeric(as.character(cyl_f))[1:6])

cat("Mean wrong:", mean(as.numeric(cyl_f)),
    "| Mean right:",
    mean(as.numeric(as.character(cyl_f))), "\n")

# Unused factor levels
sub <- subset(dm, cut %in% c("Ideal", "Premium"))

cat("\nPitfall 2 - Unused levels after subsetting:\n")
print(table(sub$cut))

cat("\nAfter droplevels():\n")
print(table(droplevels(sub)$cut))

# STEP 6: Graphical presentation

png("exp9_plots.png", width = 1400, height = 800, res = 120)

par(mfrow = c(2, 2))

# Graph 1: Diamond price by cut
boxplot(
  price ~ cut,
  data = dm,
  col = "skyblue",
  main = "Diamond Price by Cut",
  xlab = "Cut",
  ylab = "Price"
)

# Graph 2: Diamond count by cut
barplot(
  table(dm$cut),
  col = "tomato",
  main = "Diamond Count by Cut",
  xlab = "Cut",
  ylab = "Frequency"
)

# Graph 3: Clarity classification
barplot(
  table(clarity3),
  col = "gold",
  main = "Clarity Classification",
  xlab = "Clarity",
  ylab = "Frequency"
)

# Graph 4: Housing satisfaction
barplot(
  table(housing$Sat),
  col = "seagreen",
  main = "Housing Satisfaction",
  xlab = "Satisfaction",
  ylab = "Frequency"
)

dev.off()

# Display graph
cat("\nGraph saved successfully as exp9_plots.png\n")
browseURL("exp9_plots.png")

cat("\n========== EXPERIMENT 9 COMPLETED SUCCESSFULLY ==========\n")

