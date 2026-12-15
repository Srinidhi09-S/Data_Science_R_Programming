
# Experiment 20: Exploratory Data Analysis Using Airquality Dataset

# Load dataset
data("airquality")

# Select required variables
data <- airquality[, c("Temp", "Ozone", "Solar.R")]

# Display missing values
cat("Missing values by variable\n")
print(colSums(is.na(data)))

# Remove rows containing missing values
eda <- data[complete.cases(data), ]

cat("\nRows used:", nrow(eda), "of", nrow(data), "\n\n")

# Descriptive statistics
cat("Descriptive statistics\n")
print(summary(eda))

# Calculate means
cat("\nMeans (rounded to 2 decimals)\n")
print(round(sapply(eda, mean), 2))

# Pearson correlation
cat("\nPearson correlations\n")
print(round(cor(eda), 3))

# Function to draw graphical outputs
draw_eda <- function() {
  
  old_par <- par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )
  
  on.exit(par(old_par))
  
  # Graph 1: Ozone vs Temperature
  plot(
    eda$Temp,
    eda$Ozone,
    main = "Ozone vs Temperature",
    xlab = "Temperature (F)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # Graph 2: Ozone vs Solar Radiation
  plot(
    eda$Solar.R,
    eda$Ozone,
    main = "Ozone vs Solar Radiation",
    xlab = "Solar radiation (langley)",
    ylab = "Ozone (ppb)",
    pch = 19,
    col = "#15607A"
  )
  
  # Graph 3: Ozone Distribution
  hist(
    eda$Ozone,
    main = "Ozone Distribution",
    xlab = "Ozone (ppb)",
    col = "#80B6C8",
    border = "white"
  )
}

# 1. Display graphs in RStudio
draw_eda()

# 2. Save graphs as PNG image
image_file <- "exp20_airquality_eda.png"

png(
  image_file,
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_eda()

dev.off()

# 3. Confirm image saved
cat("\nPNG saved:", file.exists(image_file), "\n")
cat("File:", image_file, "\n")
