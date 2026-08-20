# =====================================================
# Customer Churn Prediction
# 00_load_data.R
# Author: Horim Han
# =====================================================

# Check the current working directory
getwd()

# Load the dataset
telco <- read.csv("data/raw/telco.csv")

# Inspect the dataset
head(telco)
dim(telco)
names(telco)
str(telco)
summary(telco)

# -----------------------------------------------------
# Target variable
# -----------------------------------------------------

# Churn.Label was selected as the target because it directly indicates customer churn

table(telco$Churn.Label)