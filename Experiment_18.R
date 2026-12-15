
# Experiment 18: Scatter Plot Matrix of Iris Dataset

# Load dataset
data(iris)

# Select measurement columns
measurements <- iris[, 1:4]

names(measurements) <- c(
  "Sepal length",
  "Sepal width",
  "Petal length",
  "Petal width"
)

# Species information
species <- iris$Species

# Define colours and symbols
colours <- c("#0072B2", "#D55E00", "#00805C")
symbols <- c(16, 17, 15)

group <- as.integer(species)

# Function to draw scatter plot matrix
draw_matrix <- function() {
  
  pairs(
    measurements,
    col = colours[group],
    pch = symbols[group],
    cex = 0.65,
    oma = c(6, 3, 6, 3)
  )
  
  # Add title and legend
  par(
    fig = c(0, 1, 0, 1),
    oma = rep(0, 4),
    mar = rep(0, 4),
    new = TRUE
  )
  
  plot(
    0:1, 0:1,
    type = "n",
    axes = FALSE,
    ann = FALSE,
    xaxs = "i",
    yaxs = "i"
  )
  
  text(
    0.5, 0.955,
    "Measurements by Iris Species",
    font = 2,
    cex = 1.3
  )
  
  legend(
    0.5, 0.05,
    legend = levels(species),
    col = colours,
    pch = symbols,
    horiz = TRUE,
    bty = "n",
    xjust = 0.5,
    yjust = 0.5
  )
}

# 1. Display graph in RStudio
draw_matrix()

# 2. Save graph as PNG
png(
  "exp18_iris_matrix.png",
  width = 7,
  height = 6,
  units = "in",
  res = 300
)

draw_matrix()

dev.off()

# 3. Display Pearson correlation matrix
cat("Pearson correlations (all 150 flowers)\n")

print(round(cor(measurements), 3))

# 4. Confirm image saved
cat("PNG saved:", file.exists("exp18_iris_matrix.png"), "\n")
cat("File: exp18_iris_matrix.png\n")
