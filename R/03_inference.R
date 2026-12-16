# R/03_inference.R
library(tidyverse)

data <- read.csv("data/processed/cleaned_data.csv")

# Hypothesis: There is no difference in final grades across different study hour categories.
# H0: mu1 = mu2 = mu3 ... (all group means are equal)
# H1: At least one group mean is different.

# We use Column 15 (Study Hours) as our independent variable
anova_result <- aov(final_grade ~ as.factor(x15), data = data)
summary(anova_result)

# Check Assumptions
# 1. Normality of residuals
plot(anova_result, 2)
# 2. Homogeneity of variance
# library(car)
# leveneTest(final_grade ~ as.factor(x15), data = data)
