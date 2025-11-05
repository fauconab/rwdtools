if (!dir.exists("../outputs")) {
  dir.create("../outputs")
}

# Function to extract forest plot data from regression models
extract_forest_data <- function(model,
                                 exclude_intercept = TRUE,
                                 exponentiate = TRUE,
                                 variable_labels = NULL) {
  
  # Extract coefficients based on model type
  if (inherits(model, "glm") || inherits(model, "lm")) {
    coef_summary <- summary(model)$coefficients
    
    # Get estimates and standard errors
    estimates <- coef_summary[, "Estimate"]
    std_errors <- coef_summary[, "Std. Error"]
    
    # Calculate confidence intervals
    if (exponentiate) {
      point_est <- exp(estimates)
      ci_lower <- exp(estimates - 1.96 * std_errors)
      ci_upper <- exp(estimates + 1.96 * std_errors)
    } else {
      point_est <- estimates
      ci_lower <- estimates - 1.96 * std_errors
      ci_upper <- estimates + 1.96 * std_errors
    }
    
    # Get variable names
    var_names <- rownames(coef_summary)
    
  } else if (inherits(model, "coxph")) {
    # Handle Cox proportional hazards models
    coef_summary <- summary(model)$coefficients
    
    point_est <- coef_summary[, "exp(coef)"]
    ci_lower <- coef_summary[, "lower .95"]
    ci_upper <- coef_summary[, "upper .95"]
    
    var_names <- rownames(coef_summary)
    
  } else {
    stop("Model type not supported. Use glm, lm, or coxph models.")
  }
  
  # Create data frame
  forest_data <- data.frame(
    label = var_names,
    estimate = point_est,
    lower_ci = ci_lower,
    upper_ci = ci_upper,
    stringsAsFactors = FALSE
  )
  
  # Remove intercept if requested
  if (exclude_intercept) {
    forest_data <- forest_data[forest_data$label != "(Intercept)", ]
  }
  
  # Apply custom labels if provided
  if (!is.null(variable_labels)) {
    for (i in 1:nrow(forest_data)) {
      if (forest_data$label[i] %in% names(variable_labels)) {
        forest_data$label[i] <- variable_labels[[forest_data$label[i]]]
      }
    }
  }
  
  return(forest_data)
}

# Enhanced function to extract forest plot data from multiple models
extract_forest_data_multiple <- function(model_list,
                                          model_names = NULL,
                                          exclude_intercept = TRUE,
                                          exponentiate = TRUE,
                                          variable_labels = NULL) {
  
  # If single model provided, convert to list
  if (!is.list(model_list) || "coefficients" %in% names(model_list)) {
    model_list <- list(model_list)
  }
  
  # Set default model names if not provided
  if (is.null(model_names)) {
    if (length(model_list) == 1) {
      model_names <- "Model"
    } else {
      model_names <- paste0("Model ", 1:length(model_list))
    }
  }
  
  # Extract data from each model
  all_forest_data <- list()
  
  for (i in 1:length(model_list)) {
    forest_data <- extract_forest_data(
      model = model_list[[i]],
      exclude_intercept = exclude_intercept,
      exponentiate = exponentiate,
      variable_labels = variable_labels
    )
    
    # Add model identifier
    forest_data$model <- model_names[i]
    
    all_forest_data[[i]] <- forest_data
  }
  
  # Combine all data
  combined_data <- do.call(rbind, all_forest_data)
  
  return(combined_data)
}

# Function to create forest plots
create_forest_plot <- function(data,
                                estimate_col = "estimate",
                                lower_ci_col = "lower_ci",
                                upper_ci_col = "upper_ci",
                                label_col = "label",
                                subgroup_col = NULL,
                                estimate_type = "OR",
                                title = NULL,
                                output_path = "../outputs/forest_plot.png",
                                width = 10,
                                height = 8,
                                reference_line = 1,
                                show_stats = TRUE,
                                color_by_model = FALSE) {
  
  # Load required library
  if (!require("ggplot2")) {
    install.packages("ggplot2")
    library(ggplot2)
  }
  
  # Prepare data
  plot_data <- data.frame(
    label = data[[label_col]],
    estimate = data[[estimate_col]],
    lower_ci = data[[lower_ci_col]],
    upper_ci = data[[upper_ci_col]],
    stringsAsFactors = FALSE
  )
  
  # Add subgroup if provided
  if (!is.null(subgroup_col) && subgroup_col %in% names(data)) {
    plot_data$subgroup <- data[[subgroup_col]]
  } else {
    plot_data$subgroup <- ""
  }
  
  # Check if model column exists for coloring
  if (color_by_model && "model" %in% names(data)) {
    plot_data$model <- data$model
  }
  
  # Add row numbers for plotting (reverse order so first row is at top)
  plot_data$row <- nrow(plot_data):1
  
  # Create text for estimates and CI
  if (show_stats) {
    plot_data$stats_text <- paste0(
      round(plot_data$estimate, 2),
      " (", round(plot_data$lower_ci, 2),
      "-", round(plot_data$upper_ci, 2), ")"
    )
  }
  
  # Determine x-axis limits with extra padding
  x_range <- range(c(plot_data$lower_ci, plot_data$upper_ci, reference_line), na.rm = TRUE)
  x_span <- diff(x_range)
  
  # Add 30% padding on each side for labels and stats
  x_min <- x_range[1] - (x_span * 0.3)
  x_max <- x_range[2] + (x_span * 0.3)
  
  # Calculate positions for text
  text_left_position <- x_min + (x_span * 0.05)
  text_right_position <- x_max - (x_span * 0.05)
  
  # Create base plot
  if (color_by_model && "model" %in% names(plot_data)) {
    p <- ggplot(plot_data, aes(x = estimate, y = row, color = model, group = model))
  } else {
    p <- ggplot(plot_data, aes(x = estimate, y = row))
  }
  
  p <- p +
    # Reference line
    geom_vline(xintercept = reference_line, linetype = "dashed", color = "gray50") +
    # Error bars
    geom_errorbarh(aes(xmin = lower_ci, xmax = upper_ci), height = 0.2, size = 0.8) +
    # Point estimates
    geom_point(size = 3, shape = 18) +
    # Labels on the left
    geom_text(aes(x = text_left_position, label = label), 
              hjust = 0, size = 3.5, color = "black") +
    # Statistics on the right
    {if(show_stats) geom_text(aes(x = text_right_position, label = stats_text), 
                              hjust = 1, size = 3.5, color = "black")} +
    # Scales and labels
    scale_x_continuous(
      name = paste0(estimate_type, " (95% CI)"),
      limits = c(x_min, x_max),
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      breaks = NULL,
      name = "",
      expand = expansion(mult = c(0.02, 0.02))  # Small padding top and bottom
    ) +
    # Theme
    theme_classic() +
    theme(
      axis.line.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major.x = element_line(color = "gray90"),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.margin = margin(10, 10, 10, 10),
      axis.text.x = element_text(margin = margin(t = 5))
    )
  
  # Add title if provided
  if (!is.null(title)) {
    p <- p + ggtitle(title)
  }
  
  # Add legend if coloring by model
  if (color_by_model && "model" %in% names(plot_data)) {
    p <- p + theme(legend.position = "bottom",
                   legend.title = element_text(face = "bold"))
  }
  
  # Save plot
  ggsave(output_path, plot = p, width = width, height = height, dpi = 300)
  
  # Display plot
  print(p)
  
  return(p)
}

# Function to format regression results into publication-ready tables
format_regression_table <- function(model_list,
                                     model_names = NULL,
                                     outcome_name = NULL,
                                     estimate_type = "OR",
                                     exponentiate = TRUE,
                                     digits = 2,
                                     p_digits = 3,
                                     include_n = TRUE,
                                     include_events = FALSE,
                                     output_path = "../outputs/regression_table.csv") {
  
  # If single model provided, convert to list
  if (!is.list(model_list) || "coefficients" %in% names(model_list)) {
    model_list <- list(model_list)
  }
  
  # Set default model names if not provided
  if (is.null(model_names)) {
    if (length(model_list) == 1) {
      model_names <- "Model"
    } else {
      model_names <- paste0("Model ", 1:length(model_list))
    }
  }
  
  # Initialize results data frame
  results <- data.frame(
    Variable = character(),
    stringsAsFactors = FALSE
  )
  
  # Process each model
  for (i in 1:length(model_list)) {
    model <- model_list[[i]]
    model_name <- model_names[i]
    
    # Extract coefficients
    if (inherits(model, "glm") || inherits(model, "lm")) {
      coef_summary <- summary(model)$coefficients
      
      # Get estimates
      estimates <- coef_summary[, "Estimate"]
      std_errors <- coef_summary[, "Std. Error"]
      
      # Get p-values - check which column name exists
      if ("Pr(>|z|)" %in% colnames(coef_summary)) {
        p_values <- coef_summary[, "Pr(>|z|)"]
      } else if ("Pr(>|t|)" %in% colnames(coef_summary)) {
        p_values <- coef_summary[, "Pr(>|t|)"]
      } else {
        p_values <- rep(NA, length(estimates))
      }
      
      # Exponentiate if requested (for logistic/Cox models)
      if (exponentiate) {
        estimates <- exp(estimates)
        ci_lower <- exp(coef_summary[, "Estimate"] - 1.96 * std_errors)
        ci_upper <- exp(coef_summary[, "Estimate"] + 1.96 * std_errors)
      } else {
        ci_lower <- estimates - 1.96 * std_errors
        ci_upper <- estimates + 1.96 * std_errors
      }
      
      # Format as text
      est_text <- paste0(
        format(round(estimates, digits), nsmall = digits),
        " (",
        format(round(ci_lower, digits), nsmall = digits),
        "-",
        format(round(ci_upper, digits), nsmall = digits),
        ")"
      )
      
      # Format p-values
      p_text <- ifelse(is.na(p_values), "",
                      ifelse(p_values < 0.001, "<0.001",
                      format(round(p_values, p_digits), nsmall = p_digits)))
      
      # Get variable names
      var_names <- rownames(coef_summary)
      
      # Create model-specific data frame
      model_df <- data.frame(
        Variable = var_names,
        stringsAsFactors = FALSE
      )
      model_df[[paste0(model_name, " - ", estimate_type, " (95% CI)")]] <- est_text
      model_df[[paste0(model_name, " - p-value")]] <- p_text
      
      # Merge with results
      if (i == 1) {
        results <- model_df
      } else {
        results <- merge(results, model_df, by = "Variable", all = TRUE)
      }
      
    } else if (inherits(model, "coxph")) {
      # Handle Cox proportional hazards models
      coef_summary <- summary(model)$coefficients
      
      estimates <- coef_summary[, "exp(coef)"]
      ci_lower <- coef_summary[, "lower .95"]
      ci_upper <- coef_summary[, "upper .95"]
      p_values <- coef_summary[, "Pr(>|z|)"]
      
      est_text <- paste0(
        format(round(estimates, digits), nsmall = digits),
        " (",
        format(round(ci_lower, digits), nsmall = digits),
        "-",
        format(round(ci_upper, digits), nsmall = digits),
        ")"
      )
      
      p_text <- ifelse(is.na(p_values), "",
                      ifelse(p_values < 0.001, "<0.001",
                      format(round(p_values, p_digits), nsmall = p_digits)))
      
      var_names <- rownames(coef_summary)
      
      model_df <- data.frame(
        Variable = var_names,
        stringsAsFactors = FALSE
      )
      model_df[[paste0(model_name, " - HR (95% CI)")]] <- est_text
      model_df[[paste0(model_name, " - p-value")]] <- p_text
      
      if (i == 1) {
        results <- model_df
      } else {
        results <- merge(results, model_df, by = "Variable", all = TRUE)
      }
    }
  }
  
  # Add model statistics as footer rows
  stats_rows <- data.frame(Variable = character(), stringsAsFactors = FALSE)
  
  for (i in 1:length(model_list)) {
    model <- model_list[[i]]
    model_name <- model_names[i]
    
    # Determine the column name to use based on model type
    if (inherits(model, "coxph")) {
      est_col_name <- paste0(model_name, " - HR (95% CI)")
    } else {
      est_col_name <- paste0(model_name, " - ", estimate_type, " (95% CI)")
    }
    
    # Get sample size
    if (include_n) {
      n <- nobs(model)
      if (!"N" %in% stats_rows$Variable) {
        row_num <- nrow(stats_rows) + 1
        stats_rows[row_num, "Variable"] <- "N"
      } else {
        row_num <- which(stats_rows$Variable == "N")
      }
      stats_rows[row_num, est_col_name] <- as.character(n)
    }
    
    # Get number of events (for survival models)
    if (include_events && inherits(model, "coxph")) {
      n_events <- model$nevent
      if (!"Events" %in% stats_rows$Variable) {
        row_num <- nrow(stats_rows) + 1
        stats_rows[row_num, "Variable"] <- "Events"
      } else {
        row_num <- which(stats_rows$Variable == "Events")
      }
      stats_rows[row_num, est_col_name] <- as.character(n_events)
    }
    
    # Get AIC
    aic_val <- AIC(model)
    if (!"AIC" %in% stats_rows$Variable) {
      row_num <- nrow(stats_rows) + 1
      stats_rows[row_num, "Variable"] <- "AIC"
    } else {
      row_num <- which(stats_rows$Variable == "AIC")
    }
    stats_rows[row_num, est_col_name] <- format(round(aic_val, 1), nsmall = 1)
  }
  
  # Combine results with statistics
  if (nrow(stats_rows) > 0) {
    # Add empty row as separator
    empty_row <- data.frame(Variable = "", stringsAsFactors = FALSE)
    for (col in names(results)[-1]) {
      empty_row[[col]] <- ""
    }
    
    # Make sure stats_rows has all the same columns as results
    for (col in names(results)) {
      if (!col %in% names(stats_rows)) {
        stats_rows[[col]] <- ""
      }
    }
    
    # Reorder columns to match results
    stats_rows <- stats_rows[, names(results)]
    
    results <- rbind(results, empty_row, stats_rows)
  }
  
  # Add outcome name as header if provided
  if (!is.null(outcome_name)) {
    header_row <- data.frame(Variable = paste0("Outcome: ", outcome_name), 
                            stringsAsFactors = FALSE)
    for (col in names(results)[-1]) {
      header_row[[col]] <- ""
    }
    results <- rbind(header_row, results)
  }
  
  # Save to CSV
  write.csv(results, output_path, row.names = FALSE, na = "")
  
  # Print to console
  print(results)
  
  return(results)
}

# ============================================================================
# EXAMPLE USAGE
# ============================================================================

# Read the patient data from inputs directory
patients <- read.csv("../inputs/patients_data.csv")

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
  output_path = "../outputs/regression_table.csv"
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
  output_path = "../outputs/forest_plot_single_model.png"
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
  output_path = "../outputs/forest_plot_comparison.png",
  color_by_model = TRUE,
  height = 10
)

cat("\nAll outputs created successfully!\n")
cat("- Regression table: ../outputs/regression_table.csv\n")
cat("- Forest plot (single model): ../outputs/forest_plot_single_model.png\n")
cat("- Forest plot (comparison): ../outputs/forest_plot_comparison.png\n")
