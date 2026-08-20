# =====================================================
# Customer Churn Prediction
# 01_data_cleaning.R
# =====================================================

# Load the dataset
telco <- read.csv("data/raw/telco.csv")

# -----------------------------------------------------
# Feature screening
# -----------------------------------------------------

# 1. Identify identifier variables
id_vars <- c("Customer.ID")

# 2. Identify data leakage variables
leakage_vars <- c(
  "Customer.Status",
  "Churn.Score",
  "Churn.Category",
  "Churn.Reason"
)

# 3. Identify geographic variables
geographic_vars <- c(
  "City",
  "Zip.Code",
  "Latitude",
  "Longitude",
  "Population"
)

# 4. Check the number of unique values in each variable
unique_counts <- sapply(telco, function(x) length(unique(x)))
constant_vars <- names(unique_counts[unique_counts == 1])

# Display constant variables
constant_vars 

# 5. Check missing-value rates
missing_rates <- colMeans(is.na(telco))

# Display variables with missing values
missing_rates[missing_rates > 0]

# No missing values were found in the dataset.

# -----------------------------------------------------
# Remove unnecessary variables
# -----------------------------------------------------

excluded_vars <- c(
  id_vars,
  leakage_vars,
  geographic_vars,
  constant_vars
)

telco_clean <- telco[, !names(telco) %in% excluded_vars]

# Check the cleaned dataset
dim(telco_clean)
names(telco_clean)

# -----------------------------------------------------
# Check data types
# -----------------------------------------------------

str(telco_clean)

char_vars <- names(telco_clean)[sapply(telco_clean, is.character)] 
char_vars

telco_clean[char_vars] <- lapply(telco_clean[char_vars], factor)

str(telco_clean)

write.csv(telco_clean, "data/processed/telco_clean.csv", row.names = FALSE)
