# Function to create descriptive summary table
create_summary_table <- function(data_path, 
                                  binary_vars, 
                                  categorical_vars, 
                                  numeric_vars,
                                  output_path = "summary_table.csv") {
  
  # Read data
  data <- read.csv(data_path, stringsAsFactors = FALSE)
  
  # Initialize results data frame
  summary_results <- data.frame(
    Characteristic = character(),
    Summary = character(),
    stringsAsFactors = FALSE
  )
  
  # Process categorical variables FIRST
  for (var in categorical_vars) {
    if (var %in% names(data)) {
      var_data <- data[[var]]
      var_table <- table(var_data, useNA = "no")
      total <- sum(var_table)
      
      for (i in 1:length(var_table)) {
        category <- names(var_table)[i]
        count <- var_table[i]
        pct <- round(count / total * 100, 1)
        
        char_name <- ifelse(i == 1, var, "")
        summary_results <- rbind(summary_results,
                                 data.frame(Characteristic = char_name,
                                            Summary = paste0(category, ": ", count, " (", pct, "%)")))
      }
    }
  }
  
  # Process numeric variables SECOND
  for (var in numeric_vars) {
    if (var %in% names(data)) {
      var_data <- data[[var]]
      
      # Line 1: n (%) not NA
      n_not_na <- sum(!is.na(var_data))
      total <- length(var_data)
      pct_not_na <- round(n_not_na / total * 100, 1)
      
      # Line 2: Mean (SD)
      mean_val <- round(mean(var_data, na.rm = TRUE), 1)
      sd_val <- round(sd(var_data, na.rm = TRUE), 1)
      
      # Line 3: Median (IQR)
      median_val <- round(median(var_data, na.rm = TRUE), 1)
      q1 <- round(quantile(var_data, 0.25, na.rm = TRUE), 1)
      q3 <- round(quantile(var_data, 0.75, na.rm = TRUE), 1)
      
      summary_results <- rbind(summary_results,
                               data.frame(Characteristic = paste0(var, " - N (%)"),
                                          Summary = paste0(n_not_na, " (", pct_not_na, "%)")))
      summary_results <- rbind(summary_results,
                               data.frame(Characteristic = paste0(var, " - Mean (SD)"),
                                          Summary = paste0(mean_val, " (", sd_val, ")")))
      summary_results <- rbind(summary_results,
                               data.frame(Characteristic = paste0(var, " - Median (IQR)"),
                                          Summary = paste0(median_val, " (", q1, ", ", q3, ")")))
    }
  }
  
  # Process binary variables LAST - only show count for 1/TRUE
  for (var in binary_vars) {
    if (var %in% names(data)) {
      var_data <- data[[var]]
      n_1 <- sum(var_data == 1 | var_data == TRUE, na.rm = TRUE)
      total <- sum(!is.na(var_data))
      pct_1 <- round(n_1 / total * 100, 1)
      
      summary_results <- rbind(summary_results,
                               data.frame(Characteristic = var,
                                          Summary = paste0(n_1, " (", pct_1, "%)")))
    }
  }
  
  # Save to CSV
  write.csv(summary_results, output_path, row.names = FALSE)
  
  # Also print to console
  print(summary_results)
  
  return(summary_results)
}

# Example usage:
# Define variable types
binary_vars <- c("cgm", "mi", "stroke", "cv_death", "heart_failure")
categorical_vars <- c("race", "ethnicity", "sex")
numeric_vars <- c("age", "bmi", "egfr", "hba1c")

# Create summary table
summary_table <- create_summary_table(
  data_path = "../inputs/patients_data.csv",
  binary_vars = binary_vars,
  categorical_vars = categorical_vars,
  numeric_vars = numeric_vars,
  output_path = "../outputs/summary_table.csv"
)
