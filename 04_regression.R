# =============================================================================
# MTH 420 Final Project: Predicting NHL Skater Salaries
# 04_regression.R: correlation, multiple linear regression, and validation
#
#   1. Pearson correlations with log salary
#   2. Full model (17 predictors + ELC) + multicollinearity check (VIF)
#   3. Reduced model by stepwise AIC + VIF reduction
#   4. Hypothesis tests
#        H1: points per game is the strongest predictor (standardized coefs)
#        H2: centers earn more than wingers after controlling for production
#        H3: points-per-game x position interaction
#        H4: hits, blocks, penalty minutes add nothing (partial F-test)
#   5. Ice time: reduced model with vs. without average ice time
#   6. Model checks: residuals, Q-Q plot, Cook's distance
#   7. Validation: 70/30 train-test split (same seed as 05_classification.R)
#
# Models in parts 1-6 are fit on all 698 players (for inference).
# Part 7 selects and fits the final model on training data only and tests it on
# players it has never seen.
#
# Input:  data/clean_stats.csv
# Output: output/*.csv, figures/*.png
#
#Only run once
#
# renv::install("ggrepel")
# renv::snapshot()
#
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(ggrepel)   # labels that don't overlap
})

df <- read_csv("data/clean_stats.csv", show_col_types = FALSE) |>
  rename(PlusMinus = `+/-`) |>                 # easier to type in formulas
  mutate(
    Pos        = factor(Pos, levels = c("C", "LW", "RW", "D")),  # C = baseline
    Conference = factor(Conference),
    Award      = factor(Award, levels = c("No", "Yes"))
  )

stopifnot(nrow(df) == 698)
# ADDED (ELC): the entry-level contract flag comes from 01_clean_data.R
if (!"ELC" %in% names(df)) stop("No ELC column - re-run 01_clean_data.R first.")
df <- df |> mutate(ELC = factor(ELC, levels = c("No", "Yes")))
dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

pos_colors <- c(C = "#0072B2", LW = "#E69F00", RW = "#009E73", D = "#CC79A7")
theme_set(theme_minimal(base_size = 12))

fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
p_str <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("= %.3f", p))  # for sentences
pct   <- function(b) 100 * (exp(b) - 1)     # log coefficient -> % change in salary

continuous_preds <- c("Age", "GP", "PPG_rate", "G", "A", "PlusMinus", "PIM",
                      "SOG", "ATOI.min", "BLK", "HIT", "TAKE", "GIVE", "Length")


# =============================================================================
# 1. Pearson correlations between log salary and each continuous predictor
# =============================================================================
cor_tab <- tibble(Variable = continuous_preds) |>
  rowwise() |>
  mutate(
    test     = list(cor.test(df[[Variable]], df$log_AAV)),
    r        = test$estimate,
    CI_lower = test$conf.int[1],
    CI_upper = test$conf.int[2],
    p_value  = test$p.value
  ) |>
  ungroup() |>
  select(-test) |>
  arrange(desc(abs(r)))

cat("\n===== 1. Pearson correlations with log salary =====\n")
print(cor_tab |> mutate(across(where(is.numeric), \(x) round(x, 3))), n = Inf)
write_csv(cor_tab, "output/correlations_log_salary.csv")


# =============================================================================
# 2. Full model: log salary on all predictors (17 from the proposal + ELC)
# =============================================================================
# ELC = verified entry-level contract (01_clean_data.R, 39 rule flags corrected).
full_formula <- log_AAV ~ Pos + Conference + Award + ELC + Age + GP + PPG_rate +
  G + A + PlusMinus + PIM + SOG + ATOI.min + BLK + HIT + TAKE + GIVE + Length

full_model <- lm(full_formula, data = df)

cat("\n===== 2. Full model =====\n")
print(summary(full_model))

# -----------------------------------------------------------------------------
# Variance inflation factors (VIF), computed by hand so no extra package is
# needed. For position (3 dummy columns) this is the generalized VIF (GVIF);
# GVIF^(1/(2*df)) is comparable across terms - square it to compare with the
# usual VIF cutoffs of 5 (moderate) and 10 (serious).
# -----------------------------------------------------------------------------
vif_table <- function(model) {
  X      <- model.matrix(model)[, -1, drop = FALSE]
  assign <- attr(model.matrix(model), "assign")[-1]
  terms  <- attr(terms(model), "term.labels")
  R      <- cor(X)
  detR   <- det(R)
  purrr_free <- lapply(seq_along(terms), function(j) {
    idx  <- which(assign == j)
    gvif <- det(R[idx, idx, drop = FALSE]) *
      det(R[-idx, -idx, drop = FALSE]) / detR
    tibble(Term = terms[j], Df = length(idx), GVIF = gvif,
           VIF_equiv = (gvif^(1 / (2 * length(idx))))^2)
  })
  bind_rows(purrr_free) |> arrange(desc(VIF_equiv))
}

vif_full <- vif_table(full_model)
cat("\n----- VIF, full model (VIF_equiv > 5 = moderate, > 10 = serious) -----\n")
print(vif_full |> mutate(across(where(is.numeric), \(x) round(x, 2))), n = Inf)
write_csv(vif_full, "output/vif_full_model.csv")


# =============================================================================
# 3. Reduced model: stepwise AIC and VIF reduction
# Keep the three variables central to the research hypotheses.
# The same procedure is applied separately to the training data.
# =============================================================================
select_model <- function(model_data) {
  
  # Ensure the dataset is a valid data frame.
  model_data <- as.data.frame(model_data)
  
  stopifnot(
    is.data.frame(model_data),
    nrow(model_data) > 0
  )
  
  # Make the formula use the local function environment.
  selection_formula <- full_formula
  environment(selection_formula) <- environment()
  
  # Fit the initial full model.
  initial_model <- lm(
    selection_formula,
    data = model_data
  )
  
  # Perform stepwise AIC selection.
  selected <- step(
    initial_model,
    scope = list(
      lower = ~ Pos + PPG_rate + ATOI.min + ELC,
      upper = selection_formula
    ),
    direction = "both",
    trace = 0
  )
  
  # Retain predictors central to the research hypotheses.
  protected <- c("Pos", "PPG_rate", "ATOI.min", "ELC")
  
  removed <- character()
  
  # Address excessive multicollinearity.
  repeat {
    
    v <- vif_table(selected)
    
    if (max(v$VIF_equiv) <= 10) {
      break
    }
    
    candidates <- setdiff(v$Term, protected)
    
    if (!length(candidates)) {
      stop("High VIF remains in protected predictors.")
    }
    
    high <- intersect(
      v$Term[v$VIF_equiv > 10],
      candidates
    )
    
    if (length(high)) {
      candidates <- high
    }
    
    # Evaluate alternative models.
    alternatives <- lapply(
      candidates,
      function(term) {
        
        alternative_formula <- reformulate(
          setdiff(
            attr(terms(selected), "term.labels"),
            term
          ),
          response = "log_AAV"
        )
        
        lm(
          alternative_formula,
          data = model_data
        )
      }
    )
    
    # Identify the model with the lowest maximum VIF.
    max_vif <- vapply(
      alternatives,
      function(m) {
        max(vif_table(m)$VIF_equiv)
      },
      numeric(1)
    )
    
    best <- which.min(max_vif)
    
    removed <- c(
      removed,
      candidates[best]
    )
    
    selected <- alternatives[[best]]
  }
  
  cat(
    "Removed for VIF:",
    paste(removed, collapse = ", "),
    "\n"
  )
  
  # Return the final formula without retaining
  # the temporary function environment.
  final_formula <- formula(selected)
  
  environment(final_formula) <- environment(full_formula)
  
  return(final_formula)
}

reduced_formula <- select_model(df)
reduced_model <- lm(reduced_formula, data = df)

cat("\n===== 3. Reduced model (stepwise AIC) =====\n")
cat("Formula:", deparse(formula(reduced_model), width.cutoff = 500), "\n")
print(summary(reduced_model))

dropped <- setdiff(attr(terms(full_model), "term.labels"),
                   attr(terms(reduced_model), "term.labels"))
cat("Dropped by stepwise AIC:", paste(dropped, collapse = ", "), "\n")

vif_reduced <- vif_table(reduced_model)
cat("\n----- VIF, reduced model -----\n")
print(vif_reduced |> mutate(across(where(is.numeric), \(x) round(x, 2))), n = Inf)
write_csv(vif_reduced, "output/vif_reduced_model.csv")

# Coefficient table with 95% CIs and % change in salary
coef_table <- function(model) {
  ci <- confint(model)
  as_tibble(summary(model)$coefficients, rownames = "Term") |>
    rename(Estimate = Estimate, SE = `Std. Error`, t = `t value`,
           p_value = `Pr(>|t|)`) |>
    mutate(CI_lower = ci[, 1], CI_upper = ci[, 2],
           Pct_change = pct(Estimate))
}

reduced_coefs <- coef_table(reduced_model)
write_csv(reduced_coefs, "output/coefficients_reduced_model.csv")
write_csv(coef_table(full_model), "output/coefficients_full_model.csv")

model_compare <- tibble(
  Model  = c("Full", "Reduced (stepwise AIC + VIF)"),
  n_predictors = c(length(attr(terms(full_model), "term.labels")),
                   length(attr(terms(reduced_model), "term.labels"))),
  n_coefficients = c(length(coef(full_model)) - 1, length(coef(reduced_model)) - 1),
  R2     = c(summary(full_model)$r.squared, summary(reduced_model)$r.squared),
  Adj_R2 = c(summary(full_model)$adj.r.squared, summary(reduced_model)$adj.r.squared),
  AIC    = c(AIC(full_model), AIC(reduced_model)),
  Resid_SE = c(sigma(full_model), sigma(reduced_model))
)
cat("\n----- Full vs. reduced -----\n")
print(model_compare |> mutate(across(where(is.numeric), \(x) round(x, 3))))
write_csv(model_compare, "output/model_comparison.csv")


# -----------------------------------------------------------------------------
# ELC effect: compare the reduced model with and without the verified ELC flag.
no_elc_model <- update(reduced_model, . ~ . - ELC)
elc_F <- anova(no_elc_model, reduced_model)
b_elc <- coef(reduced_model)["ELCYes"]
cat(sprintf("\nELC: %+.1f%% salary vs. same stats on a regular deal; partial F = %.2f, p %s\n",
            pct(b_elc), elc_F$F[2], p_str(elc_F$`Pr(>F)`[2])))
elc_compare <- tibble(
  Model = c("Reduced without ELC", "Reduced with ELC"),
  Adj_R2 = c(summary(no_elc_model)$adj.r.squared,
             summary(reduced_model)$adj.r.squared),
  AIC = c(AIC(no_elc_model), AIC(reduced_model)))
print(elc_compare)
write_csv(elc_compare, "output/elc_comparison.csv")

# =============================================================================
# 4. Hypothesis tests
# =============================================================================

# -----------------------------------------------------------------------------
# H1: Which predictors matter most? Standardized coefficients
#   Continuous predictors are converted to z-scores, so each coefficient is
#   the change in SDs of log salary for a 1-SD increase. Bigger |beta| = stronger.
# -----------------------------------------------------------------------------
cont_in_reduced <- intersect(continuous_preds, attr(terms(reduced_model), "term.labels"))

df_std <- df |> mutate(across(all_of(c("log_AAV", cont_in_reduced)), \(x) as.numeric(scale(x))))
std_model <- lm(formula(reduced_model), data = df_std)

std_coefs <- coef_table(std_model) |>
  filter(Term %in% cont_in_reduced) |>
  transmute(Term, Std_beta = Estimate, CI_lower, CI_upper, p_value) |>
  arrange(desc(abs(Std_beta)))

cat("\n===== H1. Standardized coefficients (per 1 SD, reduced model) =====\n")
print(std_coefs |> mutate(across(where(is.numeric), \(x) round(x, 3))), n = Inf)
write_csv(std_coefs, "output/h1_standardized_coefficients.csv")

p_std <- ggplot(std_coefs, aes(Std_beta, reorder(Term, abs(Std_beta)))) +
  geom_vline(xintercept = 0, color = "grey50") +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2) +
  geom_point(size = 2.5, color = "#0072B2") +
  labs(title = "Standardized coefficients (reduced model)",
       subtitle = "SD change in log salary per 1 SD increase, with 95% CIs",
       x = "Standardized coefficient", y = NULL)
ggsave("figures/h1_standardized_coefs.png", p_std,
       width = 7, height = 5, dpi = 300, bg = "white")

# Points per game in plain terms: +0.1 PPG
b_ppg  <- coef(reduced_model)["PPG_rate"]
ci_ppg <- confint(reduced_model)["PPG_rate", ]
cat(sprintf("\n+0.1 points per game -> %+.1f%% salary (95%% CI %+.1f%% to %+.1f%%), holding the rest fixed\n",
            pct(0.1 * b_ppg), pct(0.1 * ci_ppg[1]), pct(0.1 * ci_ppg[2])))

# -----------------------------------------------------------------------------
# H2: Centers vs. wingers after controlling for production
#   Position coefficients are relative to centers (the baseline).
#   Negative LW / RW = wingers earn less than centers with the same stats.
# -----------------------------------------------------------------------------
h2 <- reduced_coefs |>
  filter(Term %in% c("PosLW", "PosRW", "PosD")) |>
  transmute(Comparison = sub("Pos", "", Term) |> paste("vs. C"),
            Estimate, CI_lower, CI_upper, p_value,
            Pct_diff = pct(Estimate),
            Pct_lower = pct(CI_lower), Pct_upper = pct(CI_upper))

pos_F <- anova(update(reduced_model, . ~ . - Pos), reduced_model)

cat("\n===== H2. Position effects vs. centers (reduced model) =====\n")
print(h2 |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
cat(sprintf("Overall test of position (partial F): F = %.2f, p %s\n",
            pos_F$F[2], p_str(pos_F$`Pr(>F)`[2])))
write_csv(h2, "output/h2_position_effects.csv")

# -----------------------------------------------------------------------------
# H3: Points-per-game x position interaction
#   Does the salary return on points per game differ by position?
#   Partial F-test compares the model with and without the interaction.
# -----------------------------------------------------------------------------
interaction_model <- update(reduced_model, . ~ . + PPG_rate:Pos)
h3_F <- anova(reduced_model, interaction_model)

ic <- coef(interaction_model)
V  <- vcov(interaction_model)
slope_row <- function(pos) {
  if (pos == "C") {
    est <- ic["PPG_rate"]; se <- sqrt(V["PPG_rate", "PPG_rate"])
  } else {
    # R may name the term "PosLW:PPG_rate" or "PPG_rate:PosLW"
    term <- intersect(c(paste0("Pos", pos, ":PPG_rate"), paste0("PPG_rate:Pos", pos)),
                      names(ic))
    est  <- ic["PPG_rate"] + ic[term]
    se   <- sqrt(V["PPG_rate", "PPG_rate"] + V[term, term] + 2 * V["PPG_rate", term])
  }
  tcrit <- qt(0.975, df.residual(interaction_model))
  tibble(Pos = pos, Slope = unname(est),
         CI_lower = unname(est - tcrit * se), CI_upper = unname(est + tcrit * se),
         Pct_per_0.1_PPG = pct(0.1 * unname(est)))
}
h3_slopes <- bind_rows(lapply(c("C", "LW", "RW", "D"), slope_row))

h3_terms <- coef_table(interaction_model) |> filter(grepl(":", Term))

cat("\n===== H3. Points per game x position interaction =====\n")
cat(sprintf("Partial F-test (adding the interaction): F = %.2f, p %s\n",
            h3_F$F[2], p_str(h3_F$`Pr(>F)`[2])))
cat("\nInteraction terms (difference in PPG slope vs. centers):\n")
print(h3_terms |> select(Term, Estimate, CI_lower, CI_upper, p_value) |>
        mutate(across(where(is.numeric), \(x) round(x, 3))))
cat("\nPPG slope by position (log salary per 1.0 PPG; % per +0.1 PPG):\n")
print(h3_slopes |> mutate(across(where(is.numeric), \(x) round(x, 3))))
write_csv(h3_slopes, "output/h3_ppg_slopes_by_position.csv")

# Focused defenseman-versus-pooled-forwards slope contrast.
df_h3 <- df |> mutate(Defense = if_else(Pos == "D", 1, 0))
h3_base <- lm(reduced_formula, data = df_h3)
h3_defense <- update(h3_base, . ~ . + PPG_rate:Defense)
h3_direct_test <- anova(h3_base, h3_defense)
h3_term <- intersect(c("PPG_rate:Defense", "Defense:PPG_rate"), names(coef(h3_defense)))
stopifnot(length(h3_term) == 1)
h3_direct <- coef_table(h3_defense) |> filter(Term == h3_term) |>
  select(Term, Estimate, CI_lower, CI_upper, p_value)
write_csv(h3_direct, "output/h3_defense_vs_forwards.csv")

# -----------------------------------------------------------------------------
# H4: Physical play - do hits, blocks, and penalty minutes add anything?
#   Tested in the FULL model (stepwise may already have dropped some of them):
#   partial F-test removing all three at once, plus each one's t-test.
# -----------------------------------------------------------------------------
no_phys <- update(full_model, . ~ . - HIT - BLK - PIM)
h4_F    <- anova(no_phys, full_model)

h4 <- coef_table(full_model) |>
  filter(Term %in% c("HIT", "BLK", "PIM")) |>
  select(Term, Estimate, CI_lower, CI_upper, p_value) |>
  mutate(Pct_per_10 = pct(10 * Estimate))

cat("\n===== H4. Physical play (full model) =====\n")
print(h4 |> mutate(across(where(is.numeric), \(x) round(x, 4))))
cat(sprintf("Joint partial F-test (HIT, BLK, PIM together): F = %.2f, p %s\n",
            h4_F$F[2], p_str(h4_F$`Pr(>F)`[2])))
write_csv(h4, "output/h4_physical_play.csv")

hypothesis_tests <- tibble(
  Hypothesis = c("H2: Position", "H3: Position x PPG", "H3: Defense vs forwards", "H4: Physical play"),
  F_statistic = c(pos_F$F[2], h3_F$F[2], h3_direct_test$F[2], h4_F$F[2]),
  p_value = c(pos_F$`Pr(>F)`[2], h3_F$`Pr(>F)`[2], h3_direct_test$`Pr(>F)`[2], h4_F$`Pr(>F)`[2]))
write_csv(hypothesis_tests, "output/regression_hypothesis_tests.csv")


# =============================================================================
# 5. Ice time: does it absorb the effect of scoring?
#   Coaches may give more minutes to players they already pay more, so ice
#   time is partly a result of salary. Compare the reduced model with and
#   without it.
# =============================================================================
with_toi <- reduced_model
no_toi <- update(reduced_model, . ~ . - ATOI.min)

toi_compare <- bind_rows(
  coef_table(with_toi) |> mutate(Model = "With ice time"),
  coef_table(no_toi)   |> mutate(Model = "Without ice time")
) |>
  filter(Term %in% c("PPG_rate", "PosD", "PosLW", "PosRW", "ATOI.min")) |>
  select(Model, Term, Estimate, p_value) |>
  pivot_wider(names_from = Model, values_from = c(Estimate, p_value))

toi_fit <- tibble(
  Model  = c("With ice time", "Without ice time"),
  Adj_R2 = c(summary(with_toi)$adj.r.squared, summary(no_toi)$adj.r.squared)
)

cat("\n===== 5. Model with vs. without average ice time =====\n")
print(toi_compare |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
print(toi_fit |> mutate(Adj_R2 = round(Adj_R2, 3)))
write_csv(toi_compare, "output/ice_time_comparison.csv")
write_csv(toi_fit, "output/ice_time_model_fit.csv")


# =============================================================================
# 6. Model checks (reduced model)
# =============================================================================
diag_df <- df |>
  mutate(Fitted   = fitted(reduced_model),
         Residual = residuals(reduced_model),
         Std_res  = rstandard(reduced_model),
         Cooks_D  = cooks.distance(reduced_model))

# Residuals vs. fitted: look for no pattern and even spread (linearity,
# constant variance)
p_resid <- ggplot(diag_df, aes(Fitted, Residual, color = Pos)) +
  geom_hline(yintercept = 0, color = "grey40") +
  geom_point(alpha = 0.5) +
  geom_smooth(aes(group = 1), method = "loess", formula = y ~ x,
              se = FALSE, color = "red", linewidth = 0.8) +
  scale_color_manual(values = pos_colors) +
  labs(title = "Residuals vs. fitted values (reduced model)",
       subtitle = "Red line should stay near 0; spread should be even",
       x = "Fitted log salary", y = "Residual", color = "Position")
ggsave("figures/regression_resid_vs_fitted.png", p_resid,
       width = 7, height = 5, dpi = 300, bg = "white")

# Normal Q-Q plot of standardized residuals
p_qq <- ggplot(diag_df, aes(sample = Std_res)) +
  stat_qq(alpha = 0.5) +
  stat_qq_line(color = "red") +
  labs(title = "Normal Q-Q plot of standardized residuals (reduced model)",
       x = "Theoretical quantiles", y = "Standardized residuals")
ggsave("figures/regression_qq.png", p_qq,
       width = 6, height = 5, dpi = 300, bg = "white")

# Cook's distance: influential players (common cutoff 4/n)
cook_cut <- 4 / nrow(df)
top_cooks <- diag_df |>
  arrange(desc(Cooks_D)) |>
  select(Player.name, Team, Pos, AAV, PPG_rate, ATOI.min, Length, Cooks_D) |>
  slice_head(n = 10)

cat("\n===== 6. Model checks =====\n")
cat(sprintf("Players above the Cook's distance cutoff (4/n = %.4f): %d\n",
            cook_cut, sum(diag_df$Cooks_D > cook_cut)))
cat(sprintf("Largest Cook's distance: %.3f (values above 1 are a serious concern)\n",
            max(diag_df$Cooks_D)))
cat("\nTop 10 most influential players:\n")
print(top_cooks |> mutate(AAV = dollar(AAV), across(where(is.numeric), \(x) round(x, 3))),
      width = Inf)
write_csv(top_cooks, "output/top_cooks_distance.csv")

# Every player (all 698) with predicted vs. actual salary from the reduced
# model fit on the full dataset, sorted from most overpaid to most underpaid.
# Note: these players were also used to fit the model, so this is for
# exploring, not for judging accuracy (that is what the test set in part 7 is for).
diag_df |>
  transmute(Player.name, Team, Pos, Age, ELC, GP,   # ELC ADDED
            PPG_rate = round(PPG_rate, 2), ATOI.min = round(ATOI.min, 1), Length,
            Actual_AAV = AAV, Predicted_AAV = round(exp(Fitted)),
            Difference = round(AAV - exp(Fitted)),
            Pct_off = round(100 * (exp(Residual) - 1), 1)) |>
  arrange(desc(Pct_off)) |>
  write_excel_csv("output/all_players_predictions.csv")

p_cook <- ggplot(diag_df |> mutate(id = row_number()), aes(id, Cooks_D)) +
  geom_segment(aes(xend = id, yend = 0), color = "grey50") +
  geom_hline(yintercept = cook_cut, linetype = "dashed", color = "red") +
  geom_text_repel(data = \(d) slice_max(d, Cooks_D, n = 5),
                  aes(label = Player.name), size = 3, nudge_y = 0.003,
                  min.segment.length = 0, seed = 420) +
  labs(title = "Cook's distance (reduced model)",
       subtitle = "Dashed line = 4/n cutoff; top 5 players labeled",
       x = "Player (row number)", y = "Cook's distance")
ggsave("figures/regression_cooks_distance.png", p_cook,
       width = 8, height = 4.5, dpi = 300, bg = "white")


# =============================================================================
# 7. Validation: 70/30 train-test split
#   SAME seed and sample() call as 05_classification.R, so both scripts are
#   tested on the same 210 players.
# =============================================================================
set.seed(420)
train_index <- sample(seq_len(nrow(df)), size = floor(0.70 * nrow(df)))
train <- df[train_index, ]
test  <- df[-train_index, ]

# Select and fit independently of the test set.
training_formula <- select_model(train)
final_train <- lm(training_formula, data = train)
saveRDS(final_train, "output/final_training_model.rds")
write_csv(vif_table(final_train), "output/vif_training_model.csv")
write_csv(tibble(Row_ID = seq_len(nrow(df)), Player.name = df$Player.name,
                 Age = df$Age, Set = if_else(Row_ID %in% train_index, "Train", "Test")),
          "output/train_test_split.csv")
write_csv(tibble(Term = attr(terms(final_train), "term.labels")),
          "output/training_predictors.csv")

# Estimate expected AAV using the training-only smearing factor.
smearing_factor <- mean(exp(residuals(final_train)))
test <- test |> mutate(Pred_log = predict(final_train, newdata = test),
                       Pred_AAV = exp(Pred_log) * smearing_factor,
                       Error_log = log_AAV - Pred_log,
                       Error_AAV = AAV - Pred_AAV)
rmse_log <- sqrt(mean(test$Error_log^2))
r2_test <- 1 - sum(test$Error_log^2) / sum((test$log_AAV - mean(test$log_AAV))^2)
validation <- tibble(
  Train_n = nrow(train), Test_n = nrow(test),
  Train_Adj_R2 = summary(final_train)$adj.r.squared, Test_R2 = r2_test,
  Test_RMSE_log = rmse_log,
  Test_RMSE_dollars = sqrt(mean(test$Error_AAV^2)),
  Mean_abs_error_dollars = mean(abs(test$Error_AAV)),
  Median_abs_error_dollars = median(abs(test$Error_AAV)),
  Multiplicative_error_factor = exp(rmse_log),
  Smearing_factor = smearing_factor)

cat("\n===== 7. Validation (train 70% / test 30%) =====\n")
print(validation |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
cat(sprintf("Test RMSE of %.3f log units = predictions typically off by a factor of about %.2f (%.0f%%)\n",
            rmse_log, exp(rmse_log), 100 * (exp(rmse_log) - 1)))
write_csv(validation, "output/validation_results.csv")

# Same procedure without ELC, tested on the same players (for comparison)
no_elc_train <- lm(update(training_formula, . ~ . - ELC), data = train)
err_no_elc <- test$log_AAV - predict(no_elc_train, newdata = test)
r2_no_elc <- 1 - sum(err_no_elc^2) / sum((test$log_AAV - mean(test$log_AAV))^2)
cat(sprintf("Without ELC (same test players): Test R2 = %.3f, RMSE = %.3f\n",
            r2_no_elc, sqrt(mean(err_no_elc^2))))
write_csv(tibble(Model = c("Without ELC", "With ELC"),
                 Test_R2 = c(r2_no_elc, r2_test),
                 Test_RMSE_log = c(sqrt(mean(err_no_elc^2)), rmse_log)),
          "output/elc_validation_comparison.csv")

# Every test-set player with predicted vs. actual salary (the dots on the
# predicted-vs-actual plot), sorted from most overpaid to most underpaid
test |>
  transmute(Player.name, Team, Pos, Age, ELC, GP,   # ELC ADDED
            PPG_rate = round(PPG_rate, 2),
            ATOI.min = round(ATOI.min, 1), Length,
            Actual_AAV = AAV, Predicted_AAV = Pred_AAV,
            Pred_log, Error_log, Difference = Error_AAV,
            Pct_off = 100 * (AAV / Pred_AAV - 1)) |>
  arrange(desc(Pct_off)) |>
  write_excel_csv("output/test_set_predictions.csv")

# Biggest misses on the test set
misses <- test |>
  select(Player.name, Team, Pos, Age, ELC, PPG_rate, ATOI.min, AAV, Pred_AAV, Error_log)

underpaid <- misses |> arrange(Error_log) |> slice_head(n = 5) |>
  mutate(Type = "Paid less than predicted")
overpaid  <- misses |> arrange(desc(Error_log)) |> slice_head(n = 5) |>
  mutate(Type = "Paid more than predicted")

biggest_misses <- bind_rows(overpaid, underpaid) |>
  mutate(Pct_off = 100 * (AAV / Pred_AAV - 1))

cat("\n----- Largest over- and under-predicted salaries (test set) -----\n")
print(biggest_misses |>
        mutate(AAV = dollar(AAV), Pred_AAV = dollar(round(Pred_AAV, -3)),
               across(where(is.numeric), \(x) round(x, 2))) |>
        select(Type, Player.name, Team, Pos, Age, ELC, PPG_rate, AAV, Pred_AAV, Pct_off),
      width = Inf)
write_csv(biggest_misses, "output/biggest_misses_test_set.csv")

# Predicted vs. actual (test set)
p_pred <- ggplot(test, aes(Pred_AAV, AAV, color = Pos)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  geom_point(alpha = 0.6, size = 1.8) +
  geom_point(data = biggest_misses, aes(Pred_AAV, AAV),
             inherit.aes = FALSE, shape = 21, size = 3, stroke = 0.8,
             color = "black") +                       # ring the labeled players
  geom_label_repel(data = biggest_misses, aes(Pred_AAV, AAV, label = Player.name),
                   inherit.aes = FALSE, size = 3, label.size = 0.2,
                   fill = alpha("white", 0.85), min.segment.length = 0,
                   box.padding = 0.6, point.padding = 0.3,
                   max.overlaps = Inf, seed = 420) +
  scale_x_log10(labels = label_dollar(scale = 1e-6, suffix = "M", accuracy = 1),
                breaks = c(1e6, 2e6, 5e6, 10e6)) +
  scale_y_log10(labels = label_dollar(scale = 1e-6, suffix = "M", accuracy = 1),
                breaks = c(1e6, 2e6, 5e6, 10e6)) +
  scale_color_manual(values = pos_colors) +
  labs(title = "Predicted vs. actual salary (test set)",
       subtitle = sprintf("Test R-squared = %.2f; points on the dashed line = perfect prediction",
                          r2_test),
       x = "Predicted salary", y = "Actual salary", color = "Position")
ggsave("figures/validation_pred_vs_actual.png", p_pred,
       width = 8, height = 6, dpi = 300, bg = "white")

message("\nTables saved to output/, plots saved to figures/")



