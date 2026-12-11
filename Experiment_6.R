
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 6 - Linear Regression: Building, Evaluating and Choosing Models
# ============================================================================

# ---- Step 1: Create dataset ----

Hours <- c(2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 4, 6, 8, 10)

Attendance <- c(
  60, 65, 70, 62, 75, 80, 78, 85, 88, 90,
  95, 85, 68, 72, 92
)

Marks <- c(
  35, 41, 48, 47, 56, 63, 66, 72, 78, 83,
  90, 55, 54, 65, 82
)

d <- data.frame(Hours, Attendance, Marks)

cat("EXPERIMENT 6 - LINEAR REGRESSION\n")
cat("============================================================\n")

cat("\n[1] ORIGINAL DATASET\n")
print(d)

# ---- Step 2: Train and test split ----

test_rows <- c(3, 8, 13)

train <- d[-test_rows, ]
test <- d[test_rows, ]

cat("\n[2] TRAINING AND TESTING DATA\n")

cat("Training records:", nrow(train), "\n")
cat("Testing records:", nrow(test), "\n")

cat("\nTraining dataset:\n")
print(train)

cat("\nTesting dataset:\n")
print(test)

# ---- Step 3: Build Simple Linear Regression Model ----

m1 <- lm(Marks ~ Hours, data = train)

cat("\n[3] MODEL 1 - SIMPLE LINEAR REGRESSION\n")
cat("Formula: Marks ~ Hours\n")

print(round(coef(m1), 4))

cat("\nModel 1 Summary:\n")
print(summary(m1))

# ---- Step 4: Build Multiple Linear Regression Model ----

m2 <- lm(Marks ~ Hours + Attendance, data = train)

cat("\n[4] MODEL 2 - MULTIPLE LINEAR REGRESSION\n")
cat("Formula: Marks ~ Hours + Attendance\n")

print(round(coef(m2), 4))

cat("\nModel 2 Summary:\n")
print(summary(m2))

# ---- Step 5: Define RMSE function ----

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

# ---- Step 6: Evaluate models ----

cat("\n[5] MODEL EVALUATION\n")

# R-squared
cat("\nR-squared:\n")

cat("Model 1:",
    round(summary(m1)$r.squared, 4), "\n")

cat("Model 2:",
    round(summary(m2)$r.squared, 4), "\n")

# Adjusted R-squared
cat("\nAdjusted R-squared:\n")

cat("Model 1:",
    round(summary(m1)$adj.r.squared, 4), "\n")

cat("Model 2:",
    round(summary(m2)$adj.r.squared, 4), "\n")

# Training RMSE
cat("\nTraining RMSE:\n")

cat("Model 1:",
    round(rmse(train$Marks, fitted(m1)), 3), "\n")

cat("Model 2:",
    round(rmse(train$Marks, fitted(m2)), 3), "\n")

# Testing RMSE
cat("\nTesting RMSE:\n")

cat("Model 1:",
    round(rmse(test$Marks, predict(m1, test)), 3), "\n")

cat("Model 2:",
    round(rmse(test$Marks, predict(m2, test)), 3), "\n")

# AIC
cat("\nAIC Comparison:\n")

cat("Model 1:", round(AIC(m1), 2), "\n")
cat("Model 2:", round(AIC(m2), 2), "\n")

# ---- Step 7: Compare models ----

cat("\n[6] MODEL COMPARISON\n")

comparison <- data.frame(
  Model = c("Simple Linear Regression",
            "Multiple Linear Regression"),
  
  R_Squared = c(
    summary(m1)$r.squared,
    summary(m2)$r.squared
  ),
  
  Adjusted_R_Squared = c(
    summary(m1)$adj.r.squared,
    summary(m2)$adj.r.squared
  ),
  
  Train_RMSE = c(
    rmse(train$Marks, fitted(m1)),
    rmse(train$Marks, fitted(m2))
  ),
  
  Test_RMSE = c(
    rmse(test$Marks, predict(m1, test)),
    rmse(test$Marks, predict(m2, test))
  ),
  
  AIC = c(AIC(m1), AIC(m2))
)

print(comparison, row.names = FALSE)

# ---- Step 8: Predict student marks ----

cat("\n[7] STUDENT MARKS PREDICTION\n")

new_student <- data.frame(
  Hours = 9,
  Attendance = 80
)

prediction <- predict(m2, newdata = new_student)

cat("Study Hours: 9\n")
cat("Attendance: 80%\n")

cat("Predicted Marks:",
    round(prediction, 2), "\n")

# ---- Step 9: Actual versus predicted values ----

cat("\n[8] TEST DATA - ACTUAL VS PREDICTED\n")

actual_predicted <- data.frame(
  Actual = test$Marks,
  
  Model1_Predicted = round(
    predict(m1, newdata = test), 2
  ),
  
  Model2_Predicted = round(
    predict(m2, newdata = test), 2
  )
)

print(actual_predicted)

# ---- Step 10: Select the better model based on test RMSE ----

cat("\n[9] BEST MODEL SELECTION\n")

test_rmse1 <- rmse(test$Marks, predict(m1, test))
test_rmse2 <- rmse(test$Marks, predict(m2, test))

if (test_rmse1 < test_rmse2) {
  cat("Best model: Simple Linear Regression\n")
  cat("Reason: Lower testing RMSE.\n")
} else if (test_rmse2 < test_rmse1) {
  cat("Best model: Multiple Linear Regression\n")
  cat("Reason: Lower testing RMSE.\n")
} else {
  cat("Both models have equal testing RMSE.\n")
}

# ---- Step 11: Graphical representation ----

cat("\n[10] GENERATING GRAPHS\n")

png(
  "exp6_plots.png",
  width = 1200,
  height = 500,
  res = 110
)

par(mfrow = c(1, 2))

# Graph 1: Regression line

plot(
  train$Hours,
  train$Marks,
  pch = 19,
  col = "blue",
  xlab = "Hours Studied",
  ylab = "Marks",
  main = "Simple Linear Regression"
)

abline(
  m1,
  col = "red",
  lwd = 2
)

# Graph 2: Residual plot

plot(
  fitted(m1),
  resid(m1),
  pch = 19,
  col = "darkgreen",
  xlab = "Fitted Values",
  ylab = "Residuals",
  main = "Residual Plot"
)

abline(
  h = 0,
  lty = 2,
  col = "red",
  lwd = 2
)

dev.off()

# Display graphs in RStudio
par(mfrow = c(1, 2))

plot(
  train$Hours,
  train$Marks,
  pch = 19,
  col = "blue",
  xlab = "Hours Studied",
  ylab = "Marks",
  main = "Simple Linear Regression"
)

abline(m1, col = "red", lwd = 2)

plot(
  fitted(m1),
  resid(m1),
  pch = 19,
  col = "darkgreen",
  xlab = "Fitted Values",
  ylab = "Residuals",
  main = "Residual Plot"
)

abline(h = 0, lty = 2, col = "red", lwd = 2)

# ---- Step 12: Final output ----

cat("\n============================================================\n")

cat("EXPERIMENT 6 COMPLETED SUCCESSFULLY\n")

cat("============================================================\n")

cat("Simple Linear Regression: Completed\n")
cat("Multiple Linear Regression: Completed\n")
cat("Model Evaluation: Completed\n")
cat("Prediction: Completed\n")
cat("Model Comparison: Completed\n")
cat("Graph Generation: Completed\n")

cat("\nGraph saved as: exp6_plots.png\n")
