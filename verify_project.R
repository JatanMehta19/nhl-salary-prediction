# Check the generated data, split, model and numerical metrics.
library(readr)
library(dplyr)
library(pROC)
read_output <- function(name) read_csv(file.path("output", name), show_col_types = FALSE)
close <- function(a, b) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-7))
df <- read_csv("data/clean_stats.csv", show_col_types = FALSE)
split <- read_output("train_test_split.csv")
stopifnot(nrow(df) >= 300, !anyNA(df), all(df$GP >= 20), all(df$AAV > 0),
          !anyDuplicated(df[c("Player.name", "Age")]),
          close(log(df$AAV), df$log_AAV), close((df$G + df$A) / df$GP, df$PPG_rate),
          identical(split$Player.name, df$Player.name), all(split$Age == df$Age),
          all(split$Row_ID == seq_len(nrow(df))), all(split$Set %in% c("Train", "Test")),
          sum(split$Set == "Train") == floor(.7 * nrow(df)))
fixes <- read_csv("data/contract_verification.csv", show_col_types = FALSE)
checked <- inner_join(fixes, df, by = c("Player.name", "Age"))
stopifnot(nrow(checked) == nrow(fixes), all(checked$AAV == checked$Verified_AAV),
          all(checked$Length == checked$Verified_Length))
m <- readRDS("output/final_training_model.rds")
stopifnot(nobs(m) == sum(split$Set == "Train"),
          !"ELC" %in% attr(terms(m), "term.labels"), all(is.finite(coef(m))),
          all(read_output("vif_training_model.csv")$VIF_equiv <= 10 + 1e-8),
          all(read_output("vif_reduced_model.csv")$VIF_equiv <= 10 + 1e-8))
v <- read_output("validation_results.csv")
p <- read_output("test_set_predictions.csv")
keys <- split |> filter(Set == "Test") |> select(Player.name, Age)
stopifnot(nrow(p) == nrow(keys), !anyDuplicated(p[c("Player.name", "Age")]),
          nrow(anti_join(p, keys, by = c("Player.name", "Age"))) == 0,
          close(v$Test_RMSE_log, sqrt(mean(p$Error_log^2))),
          close(v$Test_RMSE_dollars, sqrt(mean((p$Actual_AAV - p$Predicted_AAV)^2))),
          close(v$Test_R2, 1 - sum(p$Error_log^2) /
                  sum((log(p$Actual_AAV) - mean(log(p$Actual_AAV)))^2)),
          close(v$Train_Adj_R2, summary(m)$adj.r.squared),
          close(v$Smearing_factor, mean(exp(residuals(m)))))
c <- read_output("classification_test_predictions.csv")
r <- read_output("classification_results.csv")
stopifnot(nrow(c) == nrow(keys), !anyDuplicated(c[c("Player.name", "Age")]),
          nrow(anti_join(c, keys, by = c("Player.name", "Age"))) == 0,
          all(c$Probability >= 0 & c$Probability <= 1))
cm <- table(factor(c$Actual, levels = c("No", "Yes")),
            factor(c$Predicted, levels = c("No", "Yes")))
stopifnot(close(r$Accuracy[1], sum(diag(cm))/sum(cm)),
          close(r$Sensitivity[1], cm[2,2]/sum(cm[2,])),
          close(r$Specificity[1], cm[1,1]/sum(cm[1,])),
          close(r$AUC[1], auc(roc(c$Actual, c$Probability, levels = c("No", "Yes"),
                                 direction = "<", quiet = TRUE))))
required <- c("output/summary_continuous.csv", "output/summary_categorical.csv",
  "output/summary_elc.csv", "output/salary_by_position.csv", "output/summary_tests.csv",
  "output/tukey_position.csv", "output/ci_position.csv", "output/ttest_award.csv",
  "output/correlations_log_salary.csv", "output/correlation_matrix.csv",
  "output/model_comparison.csv", "output/coefficients_full_model.csv",
  "output/coefficients_reduced_model.csv", "output/h1_standardized_coefficients.csv",
  "output/h2_position_effects.csv", "output/h3_ppg_slopes_by_position.csv",
  "output/h3_defense_vs_forwards.csv", "output/h4_physical_play.csv",
  "output/regression_hypothesis_tests.csv", "output/ice_time_comparison.csv",
  "output/ice_time_model_fit.csv", "output/top_cooks_distance.csv",
  "output/biggest_misses_test_set.csv", "output/classification_odds_ratios.csv",
  "output/classification_ppg_odds.csv", "output/classification_baseline.csv",
  "output/confusion_matrix.csv", "figures/hist_salary_raw.png", "figures/hist_salary_log.png",
  "figures/box_logsalary_position.png", "figures/heatmap_correlations.png",
  "figures/qq_anova_residuals.png", "figures/regression_resid_vs_fitted.png",
  "figures/regression_qq.png", "figures/regression_cooks_distance.png",
  "figures/validation_pred_vs_actual.png", "figures/roc_classification.png",
  "figures/final_salary_visualization.png")
stopifnot(all(file.exists(required)), all(file.info(required)$size > 0))
cat("\nAll automated verification checks passed.\n")
