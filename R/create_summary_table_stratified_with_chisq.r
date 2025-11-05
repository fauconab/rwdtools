# Function to create stratified descriptive summary table with statistical tests
create_stratified_summary_table <- function(data_path, 
                                             stratify_by,
                                             binary_vars, 
                                             categorical_vars, 
                                             numeric_vars,
                                             output_path = "stratified_summary_table.csv") {
  
  # Read data
  data <- read.csv(data_path, stringsAsFactors = FALSE)
  
  # Get unique values of stratification variable
  strata <- sort(unique(data[[stratify_by]]))
  
  # Initialize results data frame
  summary_results <- data.frame(
    Characteristic = character(),
    stringsAsFactors = FALSE
  )
  
  # Add columns for each stratum
  for (stratum in strata) {
    summary_results[[paste0(stratify_by, "_", stratum)]] <- character()
  }
  
  # Add p-value column
  summary_results[["p_value"]] <- character()
  
  # Process categorical variables FIRST
  for (var in categorical_vars) {
    if (var %in% names(data)) {
      
      # Get all unique categories across all strata
      all_categories <- unique(data[[var]])
      all_categories <- all_categories[!is.na(all_categories)]
      
      # Perform chi-square test
      test_data <- data[!is.na(data[[stratify_by]]) & !is.na(data[[var]]), ]
      chi_test <- tryCatch({
        chisq.test(table(test_data[[stratify_by]], test_data[[var]]))
      }, error = function(e) NULL)
      
      p_val <- ifelse(!is.null(chi_test), round(chi_test$p.value, 4), NA)
      p_val_text <- ifelse(!is.na(p_val), as.character(p_val), "")
      
      for (i in 1:length(all_categories)) {
        category <- all_categories[i]
        char_name <- ifelse(i == 1, var, "")
        
        # Create new row
        new_row <- data.frame(Characteristic = char_name, stringsAsFactors = FALSE)
        
        # Calculate for each stratum
        for (stratum in strata) {
          stratum_data <- data[data[[stratify_by]] == stratum & !is.na(data[[stratify_by]]), ]
          var_data <- stratum_data[[var]]
          
          count <- sum(var_data == category, na.rm = TRUE)
          total <- sum(!is.na(var_data))
          pct <- round(count / total * 100, 1)
          
          new_row[[paste0(stratify_by, "_", stratum)]] <- paste0(category, ": ", count, " (", pct, "%)")
        }
        
        # Add p-value only to first row of each variable
        new_row[["p_value"]] <- ifelse(i == 1, p_val_text, "")
        
        summary_results <- rbind(summary_results, new_row)
      }
    }
  }

# Process numeric variables SECOND
for (var in numeric_vars) {
  if (var %in% names(data)) {
    
    # Perform Wilcoxon rank-sum test (Mann-Whitney U) for continuous variables
    test_data <- data[!is.na(data[[stratify_by]]) & !is.na(data[[var]]), ]
    
    # Get unique strata values
    strata_values <- sort(unique(test_data[[stratify_by]]))
    
    # Perform test only if we have exactly 2 groups
    wilcox_test <- tryCatch({
      if (length(strata_values) == 2) {
        group1 <- test_data[[var]][test_data[[stratify_by]] == strata_values[1]]
        group2 <- test_data[[var]][test_data[[stratify_by]] == strata_values[2]]
        wilcox.test(group1, group2, exact = FALSE)
      } else {
        # For >2 groups, use Kruskal-Wallis
        kruskal.test(test_data[[var]] ~ test_data[[stratify_by]])
      }
    }, error = function(e) NULL)
    
    p_val <- ifelse(!is.null(wilcox_test), round(wilcox_test$p.value, 4), NA)
    p_val_text <- ifelse(!is.na(p_val), as.character(p_val), "")
    
    # Line 1: n (%) not NA
    new_row_n <- data.frame(Characteristic = paste0(var, " - N (%)"), stringsAsFactors = FALSE)
    new_row_mean <- data.frame(Characteristic = paste0(var, " - Mean (SD)"), stringsAsFactors = FALSE)
    new_row_median <- data.frame(Characteristic = paste0(var, " - Median (IQR)"), stringsAsFactors = FALSE)
    
    for (stratum in strata) {
      stratum_data <- data[data[[stratify_by]] == stratum & !is.na(data[[stratify_by]]), ]
      var_data <- stratum_data[[var]]
      
      # N (%)
      n_not_na <- sum(!is.na(var_data))
      total <- length(var_data)
      pct_not_na <- round(n_not_na / total * 100, 1)
      new_row_n[[paste0(stratify_by, "_", stratum)]] <- paste0(n_not_na, " (", pct_not_na, "%)")
      
      # Mean (SD)
      mean_val <- round(mean(var_data, na.rm = TRUE), 1)
      sd_val <- round(sd(var_data, na.rm = TRUE), 1)
      new_row_mean[[paste0(stratify_by, "_", stratum)]] <- paste0(mean_val, " (", sd_val, ")")
      
      # Median (IQR)
      median_val <- round(median(var_data, na.rm = TRUE), 1)
      q1 <- round(quantile(var_data, 0.25, na.rm = TRUE), 1)
      q3 <- round(quantile(var_data, 0.75, na.rm = TRUE), 1)
      new_row_median[[paste0(stratify_by, "_", stratum)]] <- paste0(median_val, " (", q1, ", ", q3, ")")
    }
    
    # Add p-value only to first row
    new_row_n[["p_value"]] <- ""
    new_row_mean[["p_value"]] <- p_val_text
    new_row_median[["p_value"]] <- ""
    
    summary_results <- rbind(summary_results, new_row_n, new_row_mean, new_row_median)
  }
}
  
  # Process binary variables LAST - only show count for 1/TRUE
  for (var in binary_vars) {
    if (var %in% names(data) && var != stratify_by) {  # Don't include stratification variable
      
      # Perform chi-square test
      test_data <- data[!is.na(data[[stratify_by]]) & !is.na(data[[var]]), ]
      chi_test <- tryCatch({
        chisq.test(table(test_data[[stratify_by]], test_data[[var]]))
      }, error = function(e) NULL)
      
      p_val <- ifelse(!is.null(chi_test), round(chi_test$p.value, 4), NA)
      p_val_text <- ifelse(!is.na(p_val), as.character(p_val), "")
      
      new_row <- data.frame(Characteristic = var, stringsAsFactors = FALSE)
      
      for (stratum in strata) {
        stratum_data <- data[data[[stratify_by]] == stratum & !is.na(data[[stratify_by]]), ]
        var_data <- stratum_data[[var]]
        
        n_1 <- sum(var_data == 1 | var_data == TRUE, na.rm = TRUE)
        total <- sum(!is.na(var_data))
        pct_1 <- round(n_1 / total * 100, 1)
        
        new_row[[paste0(stratify_by, "_", stratum)]] <- paste0(n_1, " (", pct_1, "%)")
      }
      
      new_row[["p_value"]] <- p_val_text
      
      summary_results <- rbind(summary_results, new_row)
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

# Create stratified summary table by CGM use with chi-square tests
stratified_summary <- create_stratified_summary_table(
  data_path = "../inputs/patients_data.csv",
  stratify_by = "cgm",
  binary_vars = binary_vars,
  categorical_vars = categorical_vars,
  numeric_vars = numeric_vars,
  output_path = "../inputs/stratified_summary_table.csv"
)
