
# ============================================================================
# ADM12 - Foundation of Data Science using R
# EXPERIMENT 8 - K-MEANS CLUSTERING AND EVALUATION OF CLUSTERING MODELS
# ============================================================================

cat("EXPERIMENT 8 - K-MEANS CLUSTERING\n")
cat("============================================\n\n")

# Step 1: Install and load required package

if (!requireNamespace("cluster", quietly = TRUE)) {
  install.packages("cluster", repos = "https://cloud.r-project.org")
}

library(cluster)

# Step 2: Create Customer Dataset

set.seed(123)

Income <- c(
  15, 16, 17, 18, 20, 19, 21,
  45, 48, 50, 52, 47, 49, 51,
  85, 88, 90, 92, 87, 95
)

Spending <- c(
  80, 75, 85, 78, 82, 76, 79,
  50, 45, 52, 48, 55, 47, 50,
  15, 20, 12, 18, 22, 10
)

cust <- data.frame(
  Customer = 1:20,
  Income = Income,
  Spending = Spending
)

cat("[1] ORIGINAL CUSTOMER DATASET\n")
print(cust)

# Step 3: Scale the Variables

X <- scale(cust[, c("Income", "Spending")])

cat("\n[2] SCALED DATASET\n")
print(round(X, 3))

# Step 4: Elbow Method

wss <- sapply(1:6, function(k) {
  kmeans(X, centers = k, nstart = 25)$tot.withinss
})

cat("\n[3] TOTAL WITHIN-CLUSTER SUM OF SQUARES\n")
cat("For k = 1 to 6:\n")
print(round(wss, 3))

# Step 5: Silhouette Evaluation

cat("\n[4] AVERAGE SILHOUETTE WIDTH\n")

silhouette_values <- numeric()

for (k in 2:5) {
  
  km_temp <- kmeans(X, centers = k, nstart = 25)
  
  sil <- silhouette(km_temp$cluster, dist(X))
  
  avg_sil <- mean(sil[, 3])
  
  silhouette_values[as.character(k)] <- avg_sil
  
  cat("k =", k, ":", round(avg_sil, 3), "\n")
}

# Step 6: Final K-Means Model with 3 Clusters

km <- kmeans(X, centers = 3, nstart = 25)

cust$Cluster <- km$cluster

cat("\n[5] CLUSTER SIZES\n")
print(km$size)

# Step 7: Cluster Centres in Original Units

centers <- aggregate(
  cbind(Income, Spending) ~ Cluster,
  data = cust,
  FUN = mean
)

cat("\n[6] CLUSTER CENTRES (ORIGINAL UNITS)\n")
print(centers)

# Step 8: Between-Cluster and Total Sum of Squares

cluster_percentage <- (km$betweenss / km$totss) * 100

cat("\n[7] BETWEEN_SS / TOTAL_SS:\n")
cat(round(cluster_percentage, 2), "%\n")

# Step 9: Cluster Membership

cat("\n[8] CLUSTER MEMBERSHIP\n")

membership <- cust[
  order(cust$Cluster, cust$Customer),
  c("Customer", "Cluster")
]

print(membership, row.names = FALSE)

# Step 10: Plot Elbow Method and K-Means Clusters

png(
  "exp8_kmeans.png",
  width = 1200,
  height = 550,
  res = 110
)

par(mfrow = c(1, 2))

# Elbow Plot

plot(
  1:6,
  wss,
  type = "b",
  pch = 19,
  col = "blue",
  lwd = 2,
  xlab = "Number of clusters (k)",
  ylab = "Total within-cluster SS",
  main = "Elbow Method"
)

# K-Means Cluster Plot

plot(
  cust$Income,
  cust$Spending,
  col = cust$Cluster,
  pch = 19,
  cex = 1.5,
  xlab = "Annual Income",
  ylab = "Spending Score",
  main = "K-Means Clusters (k = 3)"
)

# Display Cluster Centres

points(
  centers$Income,
  centers$Spending,
  pch = 8,
  cex = 2.5,
  lwd = 2,
  col = "black"
)

legend(
  "topright",
  legend = paste("Cluster", 1:3),
  col = 1:3,
  pch = 19,
  cex = 0.8
)

dev.off()

# Step 11: Display Graphs

if (interactive()) {
  
  par(mfrow = c(1, 2))
  
  plot(
    1:6,
    wss,
    type = "b",
    pch = 19,
    col = "blue",
    lwd = 2,
    xlab = "Number of clusters (k)",
    ylab = "Total within-cluster SS",
    main = "Elbow Method"
  )
  
  plot(
    cust$Income,
    cust$Spending,
    col = cust$Cluster,
    pch = 19,
    cex = 1.5,
    xlab = "Annual Income",
    ylab = "Spending Score",
    main = "K-Means Clusters (k = 3)"
  )
  
  points(
    centers$Income,
    centers$Spending,
    pch = 8,
    cex = 2.5,
    lwd = 2,
    col = "black"
  )
  
  legend(
    "topright",
    legend = paste("Cluster", 1:3),
    col = 1:3,
    pch = 19
  )
}

cat("\nGraph saved as exp8_kmeans.png\n")

cat("\n============================================\n")
cat("EXPERIMENT 8 COMPLETED SUCCESSFULLY\n")
cat("============================================\n")
