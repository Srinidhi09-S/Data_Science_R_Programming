install.packages(c("MASS", "fitdistrplus", "boot"))


# ============================================================================
# ADM12 - Foundation of Data Science using R
# Experiment 12 - Maximum Likelihood, Distribution Fitting and Statistical Tests
# Data: discoveries, chickwts, groundbeef
# ============================================================================

suppressPackageStartupMessages({
  library(MASS)
  library(fitdistrplus)
  library(boot)
})

cat("EXPERIMENT 12 - Maximum Likelihood, Distribution Fitting and Statistical Tests\n")
cat("=============================================================================\n\n")


# ---- Step 1: Poisson model for yearly discoveries ----

data("discoveries", package = "datasets")

x <- as.vector(discoveries)
lambda <- mean(x)

cat("[1] Great discoveries per year, 1860-1959:",
    length(x), "years\n")

cat(sprintf(
  "Mean = %.2f, variance = %.2f (Poisson expects them to be equal)\n",
  lambda, var(x)
))

k <- 0:max(x)

obs <- table(factor(x, levels = k))
expd <- length(x) * dpois(k, lambda)

oe <- round(rbind(
  observed = as.vector(obs),
  expected = expd
), 1)

colnames(oe) <- k

cat("Years with 0, 1, 2, ... discoveries:\n")
print(oe)

cat(sprintf(
  "P(more than 6 discoveries in a year) = %.4f\n",
  ppois(6, lambda, lower.tail = FALSE)
))

cat(sprintf(
  "P(no discovery in a year) = %.4f\n",
  dpois(0, lambda)
))

cat("90% of years have at most",
    qpois(0.9, lambda), "discoveries\n")

set.seed(12)

sim <- rpois(1000, lambda)

cat(sprintf(
  "Simulated 1000 Poisson years: mean = %.2f, variance = %.2f\n",
  mean(sim), var(sim)
))

# Group categories for chi-square test
group_labels <- c("0-1", "2", "3", "4", "5+")

obs_b <- table(cut(
  x,
  breaks = c(-Inf, 1.5, 2.5, 3.5, 4.5, Inf),
  labels = group_labels
))

p_b <- c(
  ppois(1, lambda),
  dpois(2, lambda),
  dpois(3, lambda),
  dpois(4, lambda),
  ppois(4, lambda, lower.tail = FALSE)
)

expected_b <- length(x) * p_b

chi <- sum((as.vector(obs_b) - expected_b)^2 / expected_b)

dfree <- length(p_b) - 1 - 1

p_value <- pchisq(chi, dfree, lower.tail = FALSE)

cat(sprintf(
  "Chi-square goodness of fit: X2 = %.2f, df = %d, p = %.4f\n",
  chi, dfree, p_value
))

barplot(
  rbind(as.vector(obs), expd),
  beside = TRUE,
  names.arg = k,
  col = c("steelblue", "grey80"),
  legend.text = c("Observed", "Poisson expected"),
  args.legend = list(bty = "n"),
  xlab = "Discoveries in a year",
  ylab = "Years",
  main = "Discoveries per year vs Poisson model"
)


# ---- Step 2: Maximum likelihood for gamma distribution ----

data("groundbeef", package = "fitdistrplus")

s <- na.omit(groundbeef$serving)

if (any(s <= 0)) {
  stop("Gamma distribution requires positive observations.")
}

cat("\n[2] Ground-beef serving sizes (g):",
    length(s), "servings\n")

print(summary(s))

# Negative log-likelihood function
negll <- function(par) {
  -sum(dgamma(
    s,
    shape = par[1],
    rate = par[2],
    log = TRUE
  ))
}

# Method of moments starting values
start <- c(
  shape = mean(s)^2 / var(s),
  rate = mean(s) / var(s)
)

opt <- optim(
  start,
  negll,
  method = "L-BFGS-B",
  lower = c(1e-6, 1e-6),
  hessian = TRUE
)

# Standard errors
se <- sqrt(diag(solve(opt$hessian)))

cat("Method-of-moments start:\n")
print(round(start, 4))

cat("optim() estimates:\n")

print(round(cbind(
  estimate = opt$par,
  std_error = se
), 5))

cat("Maximised log-likelihood:",
    round(-opt$value, 3),
    "| converged:",
    opt$convergence == 0, "\n")

# Compare with MASS fitdistr
fd <- fitdistr(
  s,
  densfun = "gamma",
  start = as.list(start),
  lower = c(1e-6, 1e-6)
)

cat("MASS::fitdistr check:\n")
print(fd)


# ---- Step 3: Compare gamma, Weibull and log-normal fits ----

f_gamma <- fitdist(s, "gamma")
f_weib <- fitdist(s, "weibull")
f_lnorm <- fitdist(s, "lnorm")

fits <- list(f_gamma, f_weib, f_lnorm)

nm <- c("gamma", "Weibull", "log-normal")

gof <- gofstat(fits, fitnames = nm)

cat("\n[3] Goodness of fit:\n")

gof_table <- rbind(
  AIC = gof$aic,
  BIC = gof$bic,
  KS_statistic = gof$ks
)

colnames(gof_table) <- nm

print(round(gof_table, 4))

# Separate KS calculations
# Note: Parameters are estimated from the same sample.
# Therefore, ordinary KS p-values are approximate diagnostics.

ks_results <- list(
  ks.test(
    s, "pgamma",
    shape = f_gamma$estimate["shape"],
    rate = f_gamma$estimate["rate"]
  ),
  
  ks.test(
    s, "pweibull",
    shape = f_weib$estimate["shape"],
    scale = f_weib$estimate["scale"]
  ),
  
  ks.test(
    s, "plnorm",
    meanlog = f_lnorm$estimate["meanlog"],
    sdlog = f_lnorm$estimate["sdlog"]
  )
)

cat("\nKS test results:\n")

for (i in seq_along(nm)) {
  
  cat(
    nm[i],
    "- KS statistic:",
    round(as.numeric(ks_results[[i]]$statistic), 4),
    "| p-value:",
    round(ks_results[[i]]$p.value, 4),
    "\n"
  )
  
  if (ks_results[[i]]$p.value < 0.05) {
    cat("Decision: Rejected\n")
  } else {
    cat("Decision: Not rejected\n")
  }
}

# Best distribution based on AIC
best_fit <- nm[which.min(gof$aic)]

cat("\nBest distribution by AIC:", best_fit, "\n")

# Density comparison and Q-Q plot
par(mfrow = c(1, 2))

denscomp(
  fits,
  legendtext = nm,
  main = "Histogram and fitted densities",
  xlab = "Serving size (g)"
)

qqcomp(
  fits,
  legendtext = nm,
  main = "Q-Q plot"
)

par(mfrow = c(1, 1))


# ---- Step 4: Bootstrap confidence interval for median ----

set.seed(12)

b <- boot(
  s,
  statistic = function(d, i) median(d[i]),
  R = 2000
)

cat("\n[4] Sample median:", median(s), "g\n")

cat(
  "Bootstrap SE:",
  round(sd(b$t), 3), "\n"
)

print(boot.ci(
  b,
  type = c("perc", "bca")
))

hist(
  b$t,
  breaks = 30,
  col = "lightblue",
  main = "Bootstrap distribution of the median",
  xlab = "Median serving size (g)"
)

abline(
  v = median(s),
  lwd = 2,
  col = "red"
)


# ---- Step 5: One-way ANOVA, assumptions and Kruskal-Wallis ----

data("chickwts", package = "datasets")

cat("\n[5] Chick weights by feed:\n")

summary_feed <- aggregate(
  weight ~ feed,
  data = chickwts,
  FUN = function(w) {
    c(
      n = length(w),
      mean = round(mean(w), 1),
      sd = round(sd(w), 1)
    )
  }
)

print(summary_feed)

# One-way ANOVA
fit <- aov(weight ~ feed, data = chickwts)

cat("\nANOVA results:\n")
print(summary(fit))

# Normality of residuals
cat("\nNormality of residuals:\n")
print(shapiro.test(residuals(fit)))

# Equality of variances
cat("\nEqual variances:\n")

print(bartlett.test(
  weight ~ feed,
  data = chickwts
))

# Tukey HSD test
tk <- TukeyHSD(fit)$feed

cat("\nTukey HSD - significant pairs (adjusted p < 0.05):\n")

significant_pairs <- tk[
  tk[, "p adj"] < 0.05,
  ,
  drop = FALSE
]

print(round(significant_pairs, 4))

# Kruskal-Wallis test
cat("\nNon-parametric check:\n")

print(kruskal.test(
  weight ~ feed,
  data = chickwts
))

# Boxplot
boxplot(
  weight ~ feed,
  data = chickwts,
  col = "wheat",
  ylab = "Weight after 6 weeks (g)",
  xlab = "Feed supplement",
  main = "Chick weight by feed supplement"
)

# Final message
cat("\n============================================================\n")
cat("EXPERIMENT 12 COMPLETED SUCCESSFULLY\n")
cat("============================================================\n")
