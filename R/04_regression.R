# R/04_regression.R
library(tidyverse)
library(car)

data <- read.csv("data/processed/cleaned_data.csv")

# Fit model
# x15 = Study Hours, x4 = Absences
model <- lm(final_grade ~ x15 + x4, data = data)
summary(model)

# Interpretations:
# - R-squared: How much variance is explained
# - Coefficients: Change in final_grade for a 1-unit increase in predictor

# Check Multicollinearity (VIF)
vif(model)

# Check Residuals
par(mfrow = c(2, 2))
plot(model)
par(mfrow = c(1, 1))