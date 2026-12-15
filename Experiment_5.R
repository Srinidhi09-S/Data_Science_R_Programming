# ============================================================
# ADM12 Foundation of Data Science using R
# Experiment 5: Introduction to NoSQL - MongoDB with R
# Simulated using R Data Frames (No MongoDB required)
# ============================================================

cat("EXPERIMENT 5 - NoSQL MongoDB Operations using R\n")
cat("================================================\n\n")

# CREATE: Create student documents
students <- data.frame(
  roll = c(101, 102, 103, 104, 105, 106),
  name = c("Asha", "Bala", "Charan", "Divya", "Eswar", "Farah"),
  dept = c("CSE", "IT", "CSE", "ECE", "IT", "CSE"),
  attendance = c(92, 78, 85, 60, 95, 70),
  marks = c(81, 55, 68, 32, 90, 47)
)

# Add flexible array-like skills field
students$skills <- I(list(
  c("R", "SQL"),
  c("Python"),
  c("R", "Python"),
  c("SQL"),
  c("R", "SQL", "Python"),
  character(0)
))

cat("Documents inserted:", nrow(students), "\n\n")

# READ: CSE students with name and marks
cat("CSE students (name and marks):\n")

print(
  students[students$dept == "CSE", c("name", "marks")]
)

# Students with marks >= 60, highest first
cat("\nStudents with marks >= 60, highest first:\n")

result <- students[students$marks >= 60,
                   c("name", "dept", "marks")]

result <- result[order(-result$marks), ]

print(result)

# Find students who know R
cat("\nStudents who know R:\n")

r_students <- students[
  sapply(students$skills, function(x) "R" %in% x),
  "name"
]

print(r_students)

# UPDATE: Change Divya's marks after revaluation
students$marks[students$name == "Divya"] <- 40

cat("\nAfter update, Divya's marks:\n")

print(
  students[students$name == "Divya", c("name", "marks")]
)

# AGGREGATION: Department-wise average marks
cat("\nDepartment-wise average marks:\n")

department_summary <- aggregate(
  marks ~ dept,
  data = students,
  FUN = mean
)

department_summary$students <- as.integer(
  table(students$dept)[department_summary$dept]
)

department_summary <- department_summary[
  order(department_summary$dept), ]

print(department_summary)

# DELETE: Remove students with marks below 45
students <- students[students$marks >= 45, ]

cat("\nDocuments after delete:", nrow(students), "\n")

# DATA ANALYSIS: Average marks of remaining students
cat(
  "Average marks of remaining students:",
  round(mean(students$marks), 2),
  "\n"
)

cat("\nFinal student records:\n")
print(students[, c("roll", "name", "dept", "attendance", "marks")])

cat("\nExperiment 5 completed successfully!\n")
