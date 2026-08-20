# =====================================================
# Customer Churn Prediction
# 03_feature_selection.R
# =====================================================

library(glmnet)

# Load the cleaned dataset
telco_clean <- read.csv("data/processed/telco_clean.csv")

# -----------------------------------------------------
# 1. Train-test split
# -----------------------------------------------------

set.seed(123)

# Separate indices by churn status
non_churn_idx <- which(telco_clean$Churn.Label == "No")
churn_idx <- which(telco_clean$Churn.Label == "Yes")

# Randomly select 80% from each group for the training set
train_non_churn <- sample(
  non_churn_idx,
  size = floor(0.8 * length(non_churn_idx))
)

train_churn <- sample(
  churn_idx,
  size = floor(0.8 * length(churn_idx))
)

# Combine the selected indices
train_idx <- c(train_non_churn, train_churn)

# Create training and test datasets
train_data <- telco_clean[train_idx, ]
test_data <- telco_clean[-train_idx, ]

dim(train_data)
dim(test_data)

prop.table(table(train_data$Churn.Label))
prop.table(table(test_data$Churn.Label))

# -----------------------------------------------------
# 2. Correlation analysis of numeric variables
# -----------------------------------------------------

# Extract numeric variables from the training set
numeric_data <- train_data[sapply(train_data, is.numeric)]

# Calculate correlation matrix
cor_matrix <- cor(numeric_data)

high_cor <- which(
  abs(cor_matrix) > 0.8 & upper.tri(cor_matrix),
  arr.ind = TRUE
)

high_cor_pairs <- data.frame(
  Variable1 = rownames(cor_matrix)[high_cor[, 1]],
  Variable2 = colnames(cor_matrix)[high_cor[, 2]],
  Correlation = cor_matrix[high_cor]
)

high_cor_pairs

# Interpretation:
# Strong correlations were observed among Tenure.in.Months,
# Total.Charges, and Total.Revenue.
# In particular, Total.Charges and Total.Revenue were highly correlated (r = 0.972).
# No variables are removed solely based on correlation at this stage.

# -----------------------------------------------------
# 3. Prepare data for regularized regression
# -----------------------------------------------------

# Create predictor matrix
x_train <- model.matrix(
  Churn.Label ~ . - Satisfaction.Score,
  data = train_data
)[, -1]
# Satisfaction.Score shows an almost deterministic relationship with churn:
# scores 1-2 correspond exclusively to churned customers,
# while scores 4-5 correspond exclusively to non-churned customers.
# Because the timing of satisfaction measurement relative to churn is unclear,
# it is excluded from the predictive model to reduce potential target leakage.

# Create target variable: No = 0, Yes = 1
y_train <- ifelse(train_data$Churn.Label == "Yes", 1, 0)

dim(x_train)
table(y_train)

# -----------------------------------------------------
# 4. Set up cross-validation
# -----------------------------------------------------

set.seed(456)

k <- 5

foldid <- integer(length(y_train))

foldid[y_train == 0] <- sample(
  rep(1:k, length.out = sum(y_train == 0))
)

foldid[y_train == 1] <- sample(
  rep(1:k, length.out = sum(y_train == 1))
)

table(foldid, y_train)

# -----------------------------------------------------
# 5. Compare Ridge, Elastic Net, and LASSO
# -----------------------------------------------------

# Candidate alpha values
alpha_values <- seq(0, 1, by = 0.1)

# Create empty objects to store results
cv_models <- vector("list", length(alpha_values))
cv_auc <- numeric(length(alpha_values))
best_lambda <- numeric(length(alpha_values))

# Run cross-validation for each alpha
for (i in seq_along(alpha_values)) {
  
  cv_models[[i]] <- cv.glmnet(
    x = x_train,
    y = y_train,
    family = "binomial",
    alpha = alpha_values[i],
    foldid = foldid,
    type.measure = "auc"
  )
  
  cv_auc[i] <- max(cv_models[[i]]$cvm)
  best_lambda[i] <- cv_models[[i]]$lambda.min
}
 
comparison <- data.frame(
  Alpha = alpha_values,
  Best_Lambda = best_lambda,
  CV_AUC = cv_auc
)

comparison

# -----------------------------------------------------
# 6. Select the regularization method
# -----------------------------------------------------

# LASSO (alpha = 1) achieved the highest CV AUC.
# Since the differences in CV AUC among LASSO and Elastic Net models
# were very small, LASSO was selected for its simpler, sparser solution.

lasso_model <- cv_models[[which(alpha_values == 1)]]

# -----------------------------------------------------
# 7. Compare lambda.min and lambda.1se
# -----------------------------------------------------

lasso_model$lambda.min
lasso_model$lambda.1se

# Extract coefficients at each lambda
coef_min <- coef(lasso_model, s = "lambda.min")
coef_1se <- coef(lasso_model, s = "lambda.1se")

# Number of selected features (excluding the intercept)
sum(coef_min[-1, ] != 0)
sum(coef_1se[-1, ] != 0)

# Compare CV AUC at lambda.min and lambda.1se
idx_min <- which(lasso_model$lambda == lasso_model$lambda.min)
idx_1se <- which(lasso_model$lambda == lasso_model$lambda.1se)

auc_min <- lasso_model$cvm[idx_min]
auc_1se <- lasso_model$cvm[idx_1se]

auc_min
auc_1se

# lambda.1se was selected because it produced a substantially sparser model
# (22 vs. 39 features) while maintaining similar cross-validated AUC.
# The non-zero coefficients at lambda.1se were retained as selected features.

# Select lambda.1se for a sparser model with similar CV performance
selected_features <- rownames(coef_1se)[-1][coef_1se[-1, 1] != 0]
selected_features