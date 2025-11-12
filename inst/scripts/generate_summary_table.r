library(rwdtools)

# Define variable types
binary_vars <- c("cgm", "mi", "stroke", "cv_death", "heart_failure")
categorical_vars <- c("race", "ethnicity", "sex")
numeric_vars <- c("age", "bmi", "egfr", "hba1c")

# Create summary table
summary_table <- create_summary_table(
  data_path = "../../inputs/patients_data.csv",
  binary_vars = binary_vars,
  categorical_vars = categorical_vars,
  numeric_vars = numeric_vars,
  output_path = "../../outputs/summary_table.csv"
)
