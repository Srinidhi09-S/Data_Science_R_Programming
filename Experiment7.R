
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 7 - Logistic Regression: Classification and Model Validation
# ============================================================================

# ---- Step 1: Create dataset ----

Hours <- c(
  1,2,3,4,5,6,7,8,9,10,2,4,
  5,6,3,7,8,9,1,5,6,4,7,10
)

Attend <- c(
  50,55,60,72,58,65,80,75,85,90,78,62,
  70,82,55,68,88,92,65,60,74,80,60,95
)

Pass <- c(
  0,0,0,0,0,1,1,1,1,1,0,0,
  1,0,0,0,1,1,0,0,1,1,0,1
)

d <- data.frame(Hours, Attend, Pass)

cat("EXPERIMENT 7 - LOGISTIC REGRESSION\n")
cat("============================================================\n")

# ---- Step 2: Display dataset ----

cat("\n[1] ORIGINAL DATASET\n")

print(d)

# ---- Step 3: Train and test split ----

test_rows <- c(2, 5, 9, 12, 17, 22)

train <- d[-test_rows, ]
test <- d[test_rows, ]

cat("\n[2] TRAINING AND TESTING DATA\n")

cat("Training records:", nrow(train), "\n")
cat("Testing records:", nrow(test), "\n")

cat("\nTraining dataset:\n")
print(train)

cat("\nTesting dataset:\n")
print(test)

# ---- Step 4: Build logistic regression model ----

model <- glm(
  Pass ~ Hours + Attend,
  data = train,
  family = binomial(link = "logit")
)

cat("\n[3] LOGISTIC REGRESSION MODEL\n")

cat("\nModel coefficients:\n")
print(round(coef(model), 4))

cat("\nModel summary:\n")
print(summary(model))

# ---- Step 5: Calculate odds ratios ----

cat("\n[4] ODDS RATIOS\n")

odds_ratio <- exp(coef(model))

print(round(odds_ratio, 4))

# ---- Step 6: Predict probabilities and classes ----

cat("\n[5] TEST SET PREDICTIONS\n")

prob <- predict(
  model,
  newdata = test,
  type = "response"
)

pred <- ifelse(prob >= 0.5, 1, 0)

prediction_results <- data.frame(
  Hours = test$Hours,
  Attendance = test$Attend,
  Probability = round(prob, 3),
  Predicted = pred,
  Actual = test$Pass
)

print(prediction_results)

# ---- Step 7: Confusion matrix ----

cat("\n[6] CONFUSION MATRIX\n")

cm <- table(
  Actual = factor(test$Pass, levels = 0:1),
  Predicted = factor(pred, levels = 0:1)
)

print(cm)

TP <- cm[2, 2]
TN <- cm[1, 1]
FP <- cm[1, 2]
FN <- cm[2, 1]

# ---- Step 8: Model evaluation ----

cat("\n[7] MODEL PERFORMANCE METRICS\n")

accuracy <- (TP + TN) / sum(cm)

precision <- ifelse(
  TP + FP > 0,
  TP / (TP + FP),
  NA
)

recall <- ifelse(
  TP + FN > 0,
  TP / (TP + FN),
  NA
)

specificity <- ifelse(
  TN + FP > 0,
  TN / (TN + FP),
  NA
)

f1_score <- ifelse(
  is.na(precision) || is.na(recall) ||
    precision + recall == 0,
  NA,
  2 * precision * recall / (precision + recall)
)

cat("Accuracy    :", round(accuracy, 3), "\n")
cat("Precision   :", round(precision, 3), "\n")
cat("Recall      :", round(recall, 3), "\n")
cat("Specificity :", round(specificity, 3), "\n")
cat("F1 Score    :", round(f1_score, 3), "\n")

# ---- Step 9: Calculate AUC ----

auc <- function(y, p) {
  
  pos <- p[y == 1]
  neg <- p[y == 0]
  
  if (length(pos) == 0 || length(neg) == 0) {
    return(NA_real_)
  }
  
  mean(
    outer(pos, neg, ">") +
      0.5 * outer(pos, neg, "==")
  )
}

test_auc <- auc(test$Pass, prob)

cat("\nAUC (Test Data):",
    round(test_auc, 3), "\n")

# ---- Step 10: Predict a new student's result ----

cat("\n[8] NEW STUDENT PREDICTION\n")

new <- data.frame(
  Hours = 6,
  Attend = 70
)

new_prob <- predict(
  model,
  newdata = new,
  type = "response"
)

new_class <- ifelse(new_prob >= 0.5, 1, 0)

cat("Study Hours: 6\n")
cat("Attendance: 70%\n")

cat("Probability of Passing:",
    round(new_prob, 3), "\n")

cat("Predicted Result:",
    ifelse(new_class == 1, "PASS", "FAIL"), "\n")

# ---- Step 11: Generate ROC curve using training data ----

cat("\n[9] ROC CURVE\n")

p_tr <- fitted(model)

th <- sort(
  unique(c(0, p_tr, 1)),
  decreasing = TRUE
)

tpr <- sapply(
  th,
  function(t) {
    mean(p_tr[train$Pass == 1] >= t)
  }
)

fpr <- sapply(
  th,
  function(t) {
    mean(p_tr[train$Pass == 0] >= t)
  }
)

# Calculate training AUC
train_auc <- auc(train$Pass, p_tr)

cat("Training AUC:",
    round(train_auc, 3), "\n")

# Save ROC graph
png(
  "exp7_roc.png",
  width = 800,
  height = 600,
  res = 110
)

plot(
  fpr,
  tpr,
  type = "l",
  lwd = 2,
  col = "blue",
  xlab = "False Positive Rate",
  ylab = "True Positive Rate",
  main = "ROC Curve - Logistic Regression",
  xlim = c(0, 1),
  ylim = c(0, 1)
)

abline(
  0, 1,
  lty = 2,
  col = "red"
)

legend(
  "bottomright",
  legend = paste("Training AUC =", round(train_auc, 3)),
  col = "blue",
  lwd = 2
)

dev.off()

# Display ROC graph in RStudio
plot(
  fpr,
  tpr,
  type = "l",
  lwd = 2,
  col = "blue",
  xlab = "False Positive Rate",
  ylab = "True Positive Rate",
  main = "ROC Curve - Logistic Regression",
  xlim = c(0, 1),
  ylim = c(0, 1)
)

abline(0, 1, lty = 2, col = "red")

legend(
  "bottomright",
  legend = paste("Training AUC =", round(train_auc, 3)),
  col = "blue",
  lwd = 2
)

# ---- Step 12: Final result ----

cat("\n============================================================\n")

cat("EXPERIMENT 7 COMPLETED SUCCESSFULLY\n")

cat("============================================================\n")

cat("Dataset creation       : Completed\n")
cat("Logistic regression    : Completed\n")
cat("Odds ratio calculation : Completed\n")
cat("Classification         : Completed\n")
cat("Confusion matrix       : Completed\n")
cat("Model evaluation       : Completed\n")
cat("AUC calculation        : Completed\n")
cat("New student prediction : Completed\n")
cat("ROC curve              : Completed\n")

cat("\nROC graph saved as: exp7_roc.png\n")
