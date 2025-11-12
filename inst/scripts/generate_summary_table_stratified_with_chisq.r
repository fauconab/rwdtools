#library(rwdtools)
source("../../R/summary_table_stratified.r")

# Define variable types
binary_vars <- c("cgm", "mi", "stroke", "cv_death", "heart_failure")
categorical_vars <- c("race", "ethnicity", "sex")
numeric_vars <- c("age", "bmi", "egfr", "hba1c")

# Create stratified summary table by CGM use with chi-square tests
stratified_summary <- create_stratified_summary_table(
  data_path = "../../inputs/patients_data.csv",
  stratify_by = "cgm",
  binary_vars = binary_vars,
  categorical_vars = categorical_vars,
  numeric_vars = numeric_vars,
  output_path = "../../outputs/stratified_summary_table.csv"

)
