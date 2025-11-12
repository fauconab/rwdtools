#library(rwdtools)
source("../../R/lr_forest_plot.r")

if (!dir.exists("../../outputs")) {
  dir.create("../../outputs")
}

# Read the patient data from inputs directory
patients <- read.csv("../../inputs/patients_data.csv")

# Define custom labels for cleaner display in plots
custom_labels <- list(
  "cgm" = "CGM Use",
  "age" = "Age (years)",
  "sexMale" = "Male vs Female",
  "raceBlack" = "Black vs White",
  "raceAsian" = "Asian vs White",
  "raceNative American" = "Native American vs White",
  "raceOther" = "Other vs White",
  "bmi" = "BMI (kg/m²)",
  "egfr" = "eGFR (mL/min/1.73m²)",
  "hba1c" = "HbA1c (%)"
)

# Fit regression models
cat("Fitting regression models...\n")

model_unadjusted <- glm(mi ~ cgm, 
                        data = patients, 
                        family = binomial())

model_adjusted <- glm(mi ~ cgm + age + sex + race, 
                      data = patients, 
                      family = binomial())

model_full <- glm(mi ~ cgm + age + sex + race + bmi + egfr + hba1c, 
                  data = patients, 
                  family = binomial())

# 1. Create regression table (saved to outputs)
cat("\nCreating regression table...\n")
regression_table <- format_regression_table(
  model_list = list(model_unadjusted, model_adjusted, model_full),
  model_names = c("Unadjusted", "Demographics Adjusted", "Fully Adjusted"),
  outcome_name = "Myocardial Infarction",
  estimate_type = "OR",
  exponentiate = TRUE,
  output_path = "../../outputs/regression_table.csv"
)

# 2. Extract forest plot data from the fully adjusted model
cat("\nExtracting forest plot data from fully adjusted model...\n")
forest_data_single <- extract_forest_data(
  model = model_full,
  exclude_intercept = TRUE,
  exponentiate = TRUE,
  variable_labels = custom_labels
)

# 3. Create forest plot from single model (saved to outputs)
cat("\nCreating forest plot for fully adjusted model...\n")
forest_plot_single <- create_forest_plot(
  data = forest_data_single,
  estimate_col = "estimate",
  lower_ci_col = "lower_ci",
  upper_ci_col = "upper_ci",
  label_col = "label",
  estimate_type = "OR",
  title = "Fully Adjusted Model: Association with Myocardial Infarction",
  output_path = "../../outputs/forest_plot_single_model.png"
)

# 4. Extract forest plot data from multiple models for comparison
cat("\nExtracting forest plot data from multiple models...\n")
forest_data_multiple <- extract_forest_data_multiple(
  model_list = list(model_adjusted, model_full),
  model_names = c("Demographics Adjusted", "Fully Adjusted"),
  exclude_intercept = TRUE,
  exponentiate = TRUE,
  variable_labels = custom_labels
)

# 5. Create forest plot comparing multiple models (saved to outputs)
cat("\nCreating comparison forest plot...\n")
forest_plot_comparison <- create_forest_plot(
  data = forest_data_multiple,
  estimate_col = "estimate",
  lower_ci_col = "lower_ci",
  upper_ci_col = "upper_ci",
  label_col = "label",
  subgroup_col = "model",
  estimate_type = "OR",
  title = "Model Comparison: Association with Myocardial Infarction",
  output_path = "../../outputs/forest_plot_comparison.png",
  color_by_model = TRUE,
  height = 10
)

cat("\nAll outputs created successfully!\n")
cat("- Regression table: ../../outputs/regression_table.csv\n")
cat("- Forest plot (single model): ../../outputs/forest_plot_single_model.png\n")
cat("- Forest plot (comparison): ../../outputs/forest_plot_comparison.png\n")
