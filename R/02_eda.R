# =====================================================
# Customer Churn Prediction
# 02_eda.R
# =====================================================

library(ggplot2)

# Load the cleaned dataset
telco_clean <- read.csv("data/processed/telco_clean.csv")

# Convert character variables to factors
char_vars <- names(telco_clean)[sapply(telco_clean, is.character)]
telco_clean[char_vars] <- lapply(telco_clean[char_vars], factor)

# -----------------------------------------------------
# 1. Target variable distribution
# -----------------------------------------------------

table(telco_clean$Churn.Label)
prop.table(table(telco_clean$Churn.Label))


ggplot(
  telco_clean,
  aes(x = Churn.Label, fill = Churn.Label)
) +
  geom_bar(show.legend = FALSE) +
  labs(
    title = "Distribution of Churn Status",
    x = "Churn Status",
    y = "Count"
  ) +
  theme_minimal()


# -----------------------------------------------------
# 2. Variable type inspection
# -----------------------------------------------------

variable_types <- data.frame(
  variable = names(telco_clean),
  class = sapply(telco_clean, class),
  row.names = NULL
)
variable_types

# -----------------------------------------------------
# 3. Summary of numeric variables
# -----------------------------------------------------

summary(telco_clean[, sapply(telco_clean,is.numeric)])

# -----------------------------------------------------
# 4. Numeric variables by churn status
# -----------------------------------------------------

# Compare age by churn status
ggplot(
  telco_clean,
  aes(x = Churn.Label, y = Age, fill = Churn.Label)
) + 
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Age by Churn Status",
    x = "Churn Status",
    y = "Age"
  ) +
  theme_minimal()
  
# Result:
# Customers who churned tend to be older than those who did not churn.
# The median age is higher in the churn group, while the overall age range is similar.

# Compare tenure by churn status

ggplot(
  telco_clean,
  aes(
    x = Churn.Label,
    y = Tenure.in.Months,
    fill = Churn.Label
  )
) +
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Tenure by Churn Status",
    x = "Churn Status",
    y = "Tenure (Months)"
  ) +
  theme_minimal()

# Result:
# Customers who churned tend to have a much shorter tenure than those who did not churn.
# The median tenure is substantially lower in the churn group.

# Compare monthly charges by churn status

ggplot(
  telco_clean,
  aes(
    x = Churn.Label,
    y = Monthly.Charge,
    fill = Churn.Label
  )
) +
  geom_boxplot(show.legend = FALSE) +
  labs(
    title = "Monthly Charge by Churn Status",
    x = "Churn Status",
    y = "Monthly Charges"
  ) +
  theme_minimal()

# Result:
# Customers who churned tend to have higher monthly charges than those who did not churn.
# Although the maximum monthly charges are similar, the median monthly charge is higher in the churn group.

table(telco_clean$Contract)
table(telco_clean$Contract, telco_clean$Churn.Label)

ggplot(
  telco_clean,
  aes(x = Contract, fill = Churn.Label)
) + 
  geom_bar(position = "fill") +
  labs(
    title = "Churn Rate by Contract Type",
    x = "Contract",
    y = "Proportion",
    fill = "Churn Status"
  ) +
  theme_minimal()

# Interpretation:
# Customers with Month-to-Month contracts exhibit the highest churn rate,
# whereas customers with One-Year and Two-Year contracts have substantially lower churn rates.
# This suggests that longer-term contracts are associated with lower customer churn.

table(telco_clean$Offer)
table(telco_clean$Offer, telco_clean$Churn.Label)

ggplot(
  telco_clean,
  aes(x = Offer, fill = Churn.Label)
) + 
  geom_bar(position = "fill") +
  labs(
    title = "Churn Rate by Offer",
    x = "Offer",
    y = "Proportion",
    fill = "Churn Status"
  ) +
  theme_minimal()

# Interpretation:
# Customers with Offer E show the highest churn rate,
# while customers with Offer A and Offer B have the lowest churn rates.
# This suggests that churn rates differ across offer categories.

table(telco_clean$Online.Security)
table(telco_clean$Online.Security, telco_clean$Churn.Label)

ggplot(
  telco_clean,
  aes(x = Online.Security, fill = Churn.Label)
) + 
  geom_bar(position = "fill") +
  labs(
    title = "Churn Rate by Online Security",
    x = "Online Security",
    y = "Proportion",
    fill = "Churn Status"
  ) +
  theme_minimal()

# Interpretation:
# Customers with Online Security exhibit a lower churn rate than those without it.
# However, the difference is relatively moderate.

table(telco_clean$Internet.Type)
table(telco_clean$Internet.Type, telco_clean$Churn.Label)

ggplot(
  telco_clean,
  aes(x = Internet.Type, fill = Churn.Label)
) + 
  geom_bar(position = "fill") +
  labs(
    title = "Churn Rate by Internet Type",
    x = "Internet Type",
    y = "Proportion",
    fill = "Churn Status"
  ) +
  theme_minimal()

# Interpretation:
# Customers using Fiber Optic internet show the highest churn rate,
# while customers using DSL or having no internet service exhibit lower churn rates.
# This suggests that churn rates vary across internet service types.

# -----------------------------------------------------
# 5. Categorical variables by churn status
# -----------------------------------------------------

table(telco_clean$Payment.Method)
table(telco_clean$Payment.Method, telco_clean$Churn.Label)

ggplot(
  telco_clean,
  aes(x = Payment.Method, fill = Churn.Label)
) + 
  geom_bar(position = "fill") +
  labs(
    title = "Churn Rate by Payment Method",
    x = "Payment Method",
    y = "Proportion",
    fill = "Churn Status"
  ) +
  theme_minimal()

# Interpretation:
# Customers paying by credit card exhibit the lowest churn rate among the three payment methods.
# However, differences across payment methods are relatively small.