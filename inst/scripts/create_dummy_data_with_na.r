# Set seed for reproducibility
set.seed(123)

# Number of patients
n <- 500

# Create categorical variables
race <- sample(c("White", "Black", "Asian", "Native American", "Other"), 
               n, replace = TRUE, 
               prob = c(0.6, 0.2, 0.1, 0.05, 0.05))

ethnicity <- sample(c("Hispanic", "Not Hispanic", "Other"), 
                    n, replace = TRUE, 
                    prob = c(0.18, 0.78, 0.04))

sex <- sample(c("Male", "Female"), 
              n, replace = TRUE, 
              prob = c(0.5, 0.5))

# Create binary variables
cgm <- sample(0:1, n, replace = TRUE, prob = c(0.7, 0.3))
mi <- sample(0:1, n, replace = TRUE, prob = c(0.9, 0.1))
stroke <- sample(0:1, n, replace = TRUE, prob = c(0.95, 0.05))
cv_death <- sample(0:1, n, replace = TRUE, prob = c(0.97, 0.03))
heart_failure <- sample(0:1, n, replace = TRUE, prob = c(0.92, 0.08))

# Create numeric variables with trends
age <- round(runif(n, 30, 45), 0)
bmi <- round(runif(n, 20, 40), 1)

# eGFR: Mean 80, SD ~10, higher with CGM, lower with adverse outcomes
egfr_base <- rnorm(n, mean = 80, sd = 10)
egfr <- egfr_base + cgm * 5 - mi * 8 - stroke * 10 - cv_death * 12 - heart_failure * 7
egfr <- round(pmax(egfr, 15), 1)  # Floor at 15 to keep realistic

# HbA1C: Mean 7, SD ~2, lower with CGM, higher with adverse outcomes, right skew
hba1c_base <- rnorm(n, mean = 7, sd = 2)
hba1c <- hba1c_base - cgm * 0.5 + mi * 0.8 + stroke * 0.7 + cv_death * 1.0 + heart_failure * 0.6
hba1c <- abs(hba1c)  # Make positive
hba1c <- round(pmax(hba1c, 4), 1)  # Floor at 4%

# Introduce missing values

# BMI: 5% missing
bmi_missing_idx <- sample(1:n, size = round(n * 0.05))
bmi[bmi_missing_idx] <- NA

# eGFR and HbA1C: 10% missing (same people)
lab_missing_idx <- sample(1:n, size = round(n * 0.10))
egfr[lab_missing_idx] <- NA
hba1c[lab_missing_idx] <- NA

# Create data frame
patients <- data.frame(
  patient_id = 1:n,
  race = race,
  ethnicity = ethnicity,
  sex = sex,
  cgm = cgm,
  mi = mi,
  stroke = stroke,
  cv_death = cv_death,
  heart_failure = heart_failure,
  age = age,
  bmi = bmi,
  egfr = egfr,
  hba1c = hba1c
)

# View first few rows
head(patients)

# Summary statistics
summary(patients)

# Check missing data patterns
cat("\nMissing data summary:\n")
cat("Age missing:", sum(is.na(patients$age)), "(", round(sum(is.na(patients$age))/n*100, 1), "%)\n")
cat("BMI missing:", sum(is.na(patients$bmi)), "(", round(sum(is.na(patients$bmi))/n*100, 1), "%)\n")
cat("eGFR missing:", sum(is.na(patients$egfr)), "(", round(sum(is.na(patients$egfr))/n*100, 1), "%)\n")
cat("HbA1C missing:", sum(is.na(patients$hba1c)), "(", round(sum(is.na(patients$hba1c))/n*100, 1), "%)\n")

# Save to CSV
write.csv(patients, "../../inputs/patients_data.csv", row.names = FALSE)
