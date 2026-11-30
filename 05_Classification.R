
# =============================================================================
# MTH 420 Final Project: Predicting NHL Skater Salaries
# 05_classification.R: logistic regression classification
#
# Goal: Predict whether a player's salary is above or below the median.
#
# Input:  data/clean_stats.csv
# Output: output/*.csv, figures/*.png
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(pROC)
})

df <- read_csv("data/clean_stats.csv", show_col_types = FALSE) |>
  mutate(
    Pos = factor(Pos, levels = c("C", "LW", "RW", "D")),
    Conference = factor(Conference),
    Award = factor(Award, levels = c("No", "Yes"))
  )

stopifnot(nrow(df) == 698)

dir.create("output", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. Create binary salary outcome
# -----------------------------------------------------------------------------

salary_median <- median(df$AAV)

df <- df |>
  mutate(
    AboveMedian = factor(
      if_else(AAV > salary_median, "Yes", "No"),
      levels = c("No", "Yes")
    )
  )

cat("\n===== Salary classification groups =====\n")
cat("Median salary:", dollar(salary_median), "\n")
print(table(df$AboveMedian))

# -----------------------------------------------------------------------------
# 2. Split data into training and testing sets
# -----------------------------------------------------------------------------

set.seed(420)

train_index <- sample(
  seq_len(nrow(df)),
  size = floor(0.70 * nrow(df))
)

train <- df[train_index, ]
test  <- df[-train_index, ]

# -----------------------------------------------------------------------------
# 3. Logistic regression model
# -----------------------------------------------------------------------------

logistic_model <- glm(
  AboveMedian ~ PPG_rate + ATOI.min + Age +
    Pos + Conference + Award + Length,
  data = train,
  family = binomial
)

cat("\n===== Logistic regression results =====\n")
print(summary(logistic_model))

# Odds ratios
odds_ratios <- exp(coef(logistic_model))

cat("\n===== Odds ratios =====\n")
print(round(odds_ratios, 3))

# -----------------------------------------------------------------------------
# 4. Predictions and confusion matrix
# -----------------------------------------------------------------------------

probabilities <- predict(
  logistic_model,
  newdata = test,
  type = "response"
)

predictions <- factor(
  if_else(probabilities >= 0.50, "Yes", "No"),
  levels = c("No", "Yes")
)

confusion <- table(
  Actual = test$AboveMedian,
  Predicted = predictions
)

cat("\n===== Confusion matrix =====\n")
print(confusion)

# -----------------------------------------------------------------------------
# 5. Classification performance
# -----------------------------------------------------------------------------

TN <- confusion["No", "No"]
TP <- confusion["Yes", "Yes"]
FP <- confusion["No", "Yes"]
FN <- confusion["Yes", "No"]

accuracy <- (TP + TN) / sum(confusion)
sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)

# ROC curve and AUC
roc_model <- roc(
  test$AboveMedian,
  probabilities,
  levels = c("No", "Yes"),
  quiet = TRUE
)

auc_value <- as.numeric(auc(roc_model))

cat("\n===== Classification performance =====\n")
cat("Accuracy:", round(accuracy, 3), "\n")
cat("Sensitivity:", round(sensitivity, 3), "\n")
cat("Specificity:", round(specificity, 3), "\n")
cat("AUC:", round(auc_value, 3), "\n")

# -----------------------------------------------------------------------------
# 6. ROC curve
# -----------------------------------------------------------------------------

p_roc <- ggroc(roc_model) +
  geom_abline(intercept = 1, slope = 1, linetype = "dashed") +
  labs(
    title = "ROC Curve: NHL Salary Classification",
    subtitle = paste("AUC =", round(auc_value, 3)),
    x = "False positive rate",
    y = "True positive rate"
  ) +
  theme_minimal()

ggsave(
  "figures/roc_classification.png",
  p_roc,
  width = 7, height = 5, dpi = 300, bg = "white"
)

# -----------------------------------------------------------------------------
# 7. Save classification results
# -----------------------------------------------------------------------------

classification_results <- tibble(
  Accuracy = accuracy,
  Sensitivity = sensitivity,
  Specificity = specificity,
  AUC = auc_value
)

write_csv(
  classification_results,
  "output/classification_results.csv"
)

message("\nClassification results saved to output/ and figures/")
