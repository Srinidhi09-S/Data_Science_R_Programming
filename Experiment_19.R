
# Experiment 19: Graphical Analysis of Airquality Dataset

# Load dataset
data("airquality")

aq <- airquality

# Convert month numbers into month names
months <- factor(
  aq$Month,
  levels = 5:9,
  labels = month.abb[5:9]
)

# Identify complete Ozone and Temperature values
has_pair <- complete.cases(aq[, c("Ozone", "Temp")])

# Function to draw three graphical panels
draw_panels <- function() {
  
  old_par <- par(
    mfrow = c(1, 3),
    mar = c(4.3, 4.35, 2.7, 0.7),
    mgp = c(2.5, 0.75, 0),
    las = 1,
    cex.main = 1
  )
  
  on.exit(par(old_par))
  
  # 1. Histogram
  hist(
    aq$Temp,
    main = "Temperature Distribution",
    xlab = "Temperature (F)",
    col = "#80B6C8",
    border = "white"
  )
  
  # 2. Scatter Plot
  plot(
    aq$Ozone[has_pair],
    aq$Temp[has_pair],
    main = "Temperature vs Ozone",
    xlab = "Ozone (ppb)",
    ylab = "Temperature (F)",
    pch = 19,
    col = "#15607A"
  )
  
  # 3. Boxplot
  boxplot(
    aq$Temp ~ months,
    main = "Temperature by Month",
    xlab = "Month",
    ylab = "Temperature (F)",
    col = "#A8CEC0",
    cex.axis = 0.9
  )
}

# 1. Display graphs in RStudio
draw_panels()

# 2. Save all three graphs in PNG format
image_file <- "exp19_airquality_panels.png"

png(
  image_file,
  width = 10,
  height = 3.7,
  units = "in",
  res = 300,
  pointsize = 15
)

draw_panels()

dev.off()

# 3. Display dataset information
cat("Temperature readings:", sum(!is.na(aq$Temp)), "\n")

cat("Complete ozone-temperature pairs:",
    sum(has_pair), "\n")

# 4. Calculate median temperature by month
cat("Median temperature by month (F)\n")

print(tapply(aq$Temp, months, median))

# 5. Confirm PNG file creation
cat("PNG saved:", file.exists(image_file), "\n")

cat("File:", image_file, "\n")
