# R/02_eda.R
library(tidyverse)

data <- read.csv("data/processed/cleaned_data.csv")

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# 1. Distribution of Final Grades
p1 <- ggplot(data, aes(x = final_grade)) +
  geom_bar(fill = "steelblue") +
  theme_minimal() +
  labs(title = "Distribution of Final Grades", x = "Grade Category", y = "Count")

# 2. Absences (Column 4 in original data) vs Final Grade
p2 <- ggplot(data, aes(x = as.factor(x4), fill = as.factor(final_grade))) +
  geom_bar(position = "dodge") +
  theme_minimal() +
  labs(title = "Absences vs. Final Grade", x = "Absence Category (Column 4)", fill = "Final Grade")

# 3. Study Hours (Column 15) vs Final Grade
p3 <- ggplot(data, aes(x = as.factor(x15), y = final_grade, fill = as.factor(final_grade))) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Study Hours Category vs. Final Grade", x = "Study Hours (Column 15)")

# 4. Correlation Heatmap (for the continuous/categorical variables)
library(reshape2)
cor_matrix <- cor(data %>% select_if(is.numeric), use = "complete.obs")
melted_cor <- melt(cor_matrix)
p4 <- ggplot(melted_cor, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

# Print plots
print(p1)
print(p2)
print(p3)
print(p4)

# Save plots
ggsave("outputs/figures/grade_dist.png", p1, width = 7, height = 5, dpi = 150)
ggsave("outputs/figures/absences_vs_grade.png", p2, width = 7, height = 5, dpi = 150)
ggsave("outputs/figures/study_hours_vs_grade.png", p3, width = 7, height = 5, dpi = 150)
ggsave("outputs/figures/correlation_heatmap.png", p4, width = 8, height = 7, dpi = 150)

cat("EDA figures saved to outputs/figures/\n")
