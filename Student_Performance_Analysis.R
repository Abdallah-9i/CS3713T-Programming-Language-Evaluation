
# ==========================================
# Student Performance Analysis
# ==========================================

# 1. Sample student data

students <- data.frame(
  student = c(
    "Student 1", "Student 2", "Student 3",
    "Student 4", "Student 5", "Student 6",
    "Student 7", "Student 8"
  ),
  programming = c(85, 72, 90, 55, 68, 40, 78, 95),
  databases = c(80, 65, 88, 60, 74, 50, 82, 92)
)


# 2. Function to analyze student performance

analyze_scores <- function(data, pass_mark = 60) {
  
  data$average <- rowMeans(data[c("programming", "databases")])
  
  data$status <- ifelse(
    data$average >= pass_mark,
    "Pass",
    "Fail"
  )
  
  list(
    results = data,
    class_average = mean(data$average),
    subject_averages = colMeans(
      data[c("programming", "databases")]
    ),
    median_average = median(data$average),
    highest_student = data$student[which.max(data$average)],
    highest_score = max(data$average),
    lowest_student = data$student[which.min(data$average)],
    lowest_score = min(data$average),
    passed = sum(data$status == "Pass"),
    failed = sum(data$status == "Fail"),
    pass_rate = mean(data$status == "Pass") * 100
  )
}


# 3. Run the analysis

analysis <- analyze_scores(students)


# 4. Display the analysis report

cat("\n========== STUDENT RESULTS ==========\n\n")

results_display <- analysis$results
results_display$average <- round(results_display$average, 1)

print(results_display, row.names = FALSE)


cat("\n========== CLASS SUMMARY ==========\n\n")

cat(sprintf("Class Average: %.2f\n", analysis$class_average))

cat(sprintf(
  "Programming Average: %.2f\n",
  analysis$subject_averages[["programming"]]
))

cat(sprintf(
  "Databases Average: %.2f\n",
  analysis$subject_averages[["databases"]]
))

cat(sprintf("Median: %.2f\n", analysis$median_average))


cat("\n========== PERFORMANCE ==========\n\n")

cat(sprintf(
  "Highest Student: %s (%.1f)\n",
  analysis$highest_student,
  analysis$highest_score
))

cat(sprintf(
  "Lowest Student: %s (%.1f)\n",
  analysis$lowest_student,
  analysis$lowest_score
))

cat(sprintf("Passed: %d\n", analysis$passed))
cat(sprintf("Failed: %d\n", analysis$failed))

cat(sprintf("Pass Rate: %.1f%%\n", analysis$pass_rate))


# 5. Visualize student averages

barplot(
  analysis$results$average,
  names.arg = analysis$results$student,
  ylim = c(0, 100),
  main = "Average Student Scores",
  xlab = "Students",
  ylab = "Average Score",
  cex.names = 0.8
)

# Display the passing mark

abline(h = 60, lty = 2)
