# =============================================================================
# MTH 420 Final Project: Predicting NHL Skater Salaries
# 05_classification.R: logistic regression classification
#
# Goal: Predict whether a player's salary is above the median ($3M).
#
# ADDED: explanation of the two models
#   Main model:       predictors selected by the training regression in
#                     04_regression.R, minus ELC (see section 3)
#   Comparison model: the same without contract length. Length is partly a
#                     RESULT of salary (teams give long deals to players they
#                     pay a lot), so the comparison shows how much it adds.
#   Run 04_regression.R first: this script reads its train/test split and
#   selected predictors from output/.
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
  rename(PlusMinus = `+/-`) |>
  mutate(
    Pos        = factor(Pos, levels = c("C", "LW", "RW", "D")),
    Conference = factor(Conference),
    Award      = factor(Award, levels = c("No", "Yes"))
  )

stopifnot(nrow(df) == 698)
# ADDED (ELC): the entry-level contract flag comes from 01_clean_data.R
if (!"ELC" %in% names(df)) stop("No ELC column - re-run 01_clean_data.R first.")
df <- df |> mutate(ELC = factor(ELC, levels = c("No", "Yes")))

dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

theme_set(theme_minimal(base_size = 12))


# -----------------------------------------------------------------------------
# 1. Create binary salary outcome
#   ADDED: note on ties - players paid exactly the threshold ($3M)
#   are counted as "No".
# -----------------------------------------------------------------------------
salary_median <- 3000000 # predefined threshold; ties are No

df <- df |>
  mutate(
    AboveMedian = factor(
      if_else(AAV > salary_median, "Yes", "No"),
      levels = c("No", "Yes")
    )
  )

cat("\n===== Salary classification groups =====\n")
cat("Salary threshold:", dollar(salary_median), "\n")
# ADDED: print how many players sit exactly at the median
# ADDED (ELC): show that every ELC player is below the median
cat("Entry-level players above the median:",
    sum(df$ELC == "Yes" & df$AboveMedian == "Yes"), "of", sum(df$ELC == "Yes"), "\n")
cat("Players paid exactly the threshold (counted as No):",
    sum(df$AAV == salary_median), "\n")
print(table(df$AboveMedian))


# -----------------------------------------------------------------------------
# 2. Train / test split (70 / 30)
#   ADDED: Use the SAME seed and the same sample() call in 04_regression.R so the
#   regression and the classification are tested on the same players.
# -----------------------------------------------------------------------------
split_data <- read_csv("output/train_test_split.csv", show_col_types = FALSE)
stopifnot(identical(split_data$Player.name, df$Player.name),
          all(split_data$Age == df$Age),
          all(split_data$Set %in% c("Train", "Test")))
train <- df[split_data$Set == "Train", ]
test <- df[split_data$Set == "Test", ]

# ADDED: check the size and class balance of each set
cat("\nTraining set:", nrow(train), "players | Test set:", nrow(test), "players\n")
cat("Above-median share - train:", round(mean(train$AboveMedian == "Yes"), 3),
    "| test:", round(mean(test$AboveMedian == "Yes"), 3), "\n")


# -----------------------------------------------------------------------------
# 3. Logistic regression models
# -----------------------------------------------------------------------------
# Primary logistic model uses exactly the training-selected regression terms.
# A second model excludes contract length as a performance-only sensitivity check
# (if Length is not selected, the comparison instead adds it).
selected_terms <- read_csv("output/training_predictors.csv", show_col_types = FALSE)$Term
# ELC is dropped here on purpose: every entry-level player earns under $1M, so
# all 46 are below the $3M threshold. ELC predicts the class perfectly
# ("perfect separation") and logistic regression cannot estimate its effect.
selected_terms <- setdiff(selected_terms, "ELC")
main_formula <- reformulate(selected_terms, response = "AboveMedian")
comparison_terms <- if ("Length" %in% selected_terms) {
  setdiff(selected_terms, "Length")
} else {
  union(selected_terms, "Length")
}
comparison_label <- if ("Length" %in% selected_terms) "Without contract length" else "With contract length"
comparison_formula <- reformulate(comparison_terms, response = "AboveMedian")
logistic_model <- glm(main_formula, data = train, family = binomial)
logistic_len <- glm(comparison_formula, data = train, family = binomial)
stopifnot(logistic_model$converged, logistic_len$converged,
          all(is.finite(coef(logistic_model))), all(is.finite(coef(logistic_len))))
cat("\n===== Logistic regression (training-selected terms) =====\n")
print(summary(logistic_model))

# -----------------------------------------------------------------------------
# 4. Odds ratios with 95% confidence intervals
#   CHANGED: odds ratios now come with 95% CIs and p-values (was ORs only)
#   OR > 1: the variable raises the odds of being above the median.
#   OR < 1: it lowers them. A CI that includes 1 = not significant.
#   Caution: predictors overlap (ice time absorbs much of the scoring effect),
#   so use this model for how well it CLASSIFIES; use the regression in
#   04_regression.R for which stats matter.
# -----------------------------------------------------------------------------
or_table <- exp(cbind(OR = coef(logistic_model), confint.default(logistic_model)))
colnames(or_table) <- c("OR", "CI_lower", "CI_upper")

or_tab <- as_tibble(or_table, rownames = "Term") |>
  filter(Term != "(Intercept)") |>
  mutate(p_value = summary(logistic_model)$coefficients[-1, "Pr(>|z|)"])

cat("\n===== Odds ratios (95% CI) =====\n")
print(or_tab |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
write_csv(or_tab, "output/classification_odds_ratios.csv")

# ADDED: points-per-game odds ratio rescaled to +0.1 PPG
# Points per game is measured in whole points per game, so its OR is per
# +1.0 PPG - a huge jump in hockey. This rescales it to +0.1 PPG.
ppg_coef <- coef(logistic_model)["PPG_rate"]
ppg_ci   <- confint.default(logistic_model)["PPG_rate", ]
cat(sprintf("\nOdds ratio per +0.1 points per game: %.3f (95%% CI %.3f to %.3f)\n",
            exp(0.1 * ppg_coef), exp(0.1 * ppg_ci[1]), exp(0.1 * ppg_ci[2])))


write_csv(tibble(Increase = 0.1, Odds_ratio = exp(0.1 * ppg_coef),
                 CI_lower = exp(0.1 * ppg_ci[1]), CI_upper = exp(0.1 * ppg_ci[2])),
          "output/classification_ppg_odds.csv")

# -----------------------------------------------------------------------------
# 5. Predictions, confusion matrix, and performance on the test set
# -----------------------------------------------------------------------------
# CHANGED: the original prediction / confusion matrix / accuracy / AUC code is
# wrapped in a function so it can be run on both models. The math is the same.
evaluate <- function(model, test_data, threshold = 0.50) {
  probs <- predict(model, newdata = test_data, type = "response")
  preds <- factor(if_else(probs >= threshold, "Yes", "No"), levels = c("No", "Yes"))
  cm    <- table(Actual = test_data$AboveMedian, Predicted = preds)
  
  TN <- cm["No",  "No"];  TP <- cm["Yes", "Yes"]
  FP <- cm["No",  "Yes"]; FN <- cm["Yes", "No"]
  
  roc_obj <- roc(test_data$AboveMedian, probs, levels = c("No", "Yes"),
                 direction = "<", quiet = TRUE)   # ADDED: direction = "<"
  
  list(
    probs = probs,
    cm    = cm,
    roc   = roc_obj,
    metrics = tibble(
      Accuracy    = (TP + TN) / sum(cm),
      Sensitivity = TP / (TP + FN),   # above-median players correctly found
      Specificity = TN / (TN + FP),   # below-median players correctly found
      AUC         = as.numeric(auc(roc_obj))
    )
  )
}

res_main <- evaluate(logistic_model, test)
res_len  <- evaluate(logistic_len,   test)

cat("\n===== Confusion matrix (main model, test set) =====\n")
print(res_main$cm)

# ADDED: baseline accuracy to compare the model against
# Baseline: always guessing the most common class in the training set
majority_class <- names(which.max(table(train$AboveMedian)))
baseline <- mean(test$AboveMedian == majority_class)
write_csv(tibble(Majority_class = majority_class, Accuracy = baseline),
          "output/classification_baseline.csv")

# CHANGED: results table now shows both models side by side
results <- bind_rows(
  res_main$metrics |> mutate(Model = "Training-selected predictors"),
  res_len$metrics  |> mutate(Model = comparison_label)
) |>
  relocate(Model)

cat("\n===== Classification performance (test set) =====\n")
print(results |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
cat(sprintf("Baseline accuracy (always guess the larger group): %.3f\n", baseline))

write_csv(results, "output/classification_results.csv")
write_csv(as.data.frame(res_main$cm), "output/confusion_matrix.csv")
write_csv(as.data.frame(res_len$cm), "output/confusion_matrix_comparison.csv")
write_csv(tibble(Player.name = test$Player.name, Age = test$Age,
                 Actual = as.character(test$AboveMedian), Probability = res_main$probs,
                 Predicted = if_else(Probability >= 0.5, "Yes", "No")),
          "output/classification_test_predictions.csv")


# -----------------------------------------------------------------------------
# 6. ROC curve
#   CHANGED (must fix): legacy.axes = TRUE puts the false positive rate (1 - specificity) on the
#   x-axis, running 0 to 1, so the axis label is now correct.
#   CHANGED (must fix): the dashed diagonal now uses intercept = 0 (was 1).
#   CHANGED: both models are drawn on the same plot.
#   The dashed diagonal is a coin flip (AUC = 0.5).
# -----------------------------------------------------------------------------
p_roc <- ggroc(setNames(list(res_main$roc, res_len$roc),
                       c("Training-selected predictors", comparison_label)),
               legacy.axes = TRUE, linewidth = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c("#0072B2", "#E69F00")) +
  coord_equal() +
  labs(
    title    = "ROC curve: salary above $3M",
    subtitle = sprintf("Test set AUC: main = %.3f, comparison = %.3f",
                       res_main$metrics$AUC, res_len$metrics$AUC),
    x = "False positive rate (1 - specificity)",
    y = "True positive rate (sensitivity)",
    color = "Model"
  )

ggsave("figures/roc_classification.png", p_roc,
       width = 7, height = 6, dpi = 300, bg = "white")

message("\nClassification results saved to output/ and figures/")