# R/06_timeseries.R
library(tidyverse)
library(forecast)
library(here)

data <- read.csv(here("data", "processed", "cleaned_data.csv"))

# ============================================================
# IMPORTANT NOTE: This dataset is cross-sectional (one row per
# student). It has no genuine date/time column. To satisfy the
# time-series requirement, we construct a SYNTHETIC chronological
# sequence by ordering students by their Student ID and treating
# each student as a sequential observation. This is a demonstration
# of the method, not a claim that student IDs represent time.
# ============================================================

# Build a chronological index
ts_df <- data %>%
  arrange(student_id) %>%
  mutate(time_index = row_number())

# Create time series object on final_grade
grade_ts <- ts(ts_df$final_grade, frequency = 1)

cat("Length of series:", length(grade_ts), "\n")
cat("Number of observations:", length(grade_ts), "\n")

# ---- 1. Visualise the series ----
plot(grade_ts,
     main = "Final Grade Across Student Sequence (Synthetic Time Index)",
     ylab = "Final Grade Category",
     xlab = "Student Sequence",
     col = "steelblue")

# ---- 2. Decomposition (needs frequency > 1, so we skip STL) ----
# A seasonal decomposition is not meaningful with frequency = 1.
# Instead, we show a moving average as the "trend".
ma_trend <- stats::filter(grade_ts, rep(1/10, 10), sides = 2)
lines(ma_trend, col = "red", lwd = 2)
legend("topright", legend = c("Observed", "10-point Moving Average"),
       col = c("steelblue", "red"), lty = 1, lwd = 2)

# ---- 3. Chronological train/test split ----
n          <- length(grade_ts)
train_size <- floor(n * 0.8)            # 80% for training
h          <- n - train_size            # holdout length (number of periods to forecast)

cat("\nTraining observations:", train_size, "\n")
cat("Holdout observations: ", h, "\n")

train_ts <- window(grade_ts, start = 1, end = train_size)
test_ts  <- window(grade_ts, start = train_size + 1, end = n)

# ---- 4. Baseline forecast (Simple Exponential Smoothing) ----
fc <- ses(train_ts, h = h)

# ---- 5. Forecast accuracy on the holdout ----
acc <- accuracy(fc, test_ts)
cat("\n=== FORECAST ACCURACY ON HOLDOUT ===\n")
print(acc)

# ---- 6. Plot forecast ----
plot(fc,
     main = "Baseline Forecast of Final Grades (SES)",
     ylab = "Final Grade Category",
     xlab = "Student Sequence")
lines(test_ts, col = "red", lwd = 2)
legend("topright", legend = c("Forecast", "Actual (Holdout)"),
       col = c("blue", "red"), lty = 1, lwd = 2)