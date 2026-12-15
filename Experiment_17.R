

# Experiment 17: Scatter Plot of Car Weight and Mileage

cars <- mtcars

image_file <- "exp17_weight_mileage.png"

# Define scatter plot function
draw_scatter <- function() {
  par(mar = c(4.5, 4.6, 2.8, 1), las = 1)
  
  plot(
    cars$wt,
    cars$mpg,
    main = "Car Weight and Fuel Mileage",
    xlab = "Weight (1,000 lb)",
    ylab = "Mileage (miles per gallon)",
    pch = 19,
    col = "#15607A",
    cex = 1.15
  )
}

# 1. Display graph in RStudio Plots pane
draw_scatter()

# 2. Save graph as PNG image
png(image_file, width = 7, height = 4,
    units = "in", res = 300)

draw_scatter()

dev.off()

# 3. Display output
cat("Cars plotted:", nrow(cars), "\n")
cat("PNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")
