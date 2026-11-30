# =============================================================================
# MTH 420 Final Project: Predicting NHL Skater Salaries
# 03_inference.R: hypothesis tests and confidence intervals
#
#   Part A: One-way ANOVA - does mean log salary differ by position? (H2)
#           + Tukey HSD, 95% CIs per position, assumption checks
#   Part B: Two-sample t-test - award / All-Star vs. no award
#
# Input:  data/clean_stats.csv
# Output: output/*.csv, figures/*.png
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(scales)
})

df <- read_csv("data/clean_stats.csv", show_col_types = FALSE) |>
  mutate(
    Pos   = factor(Pos,   levels = c("C", "LW", "RW", "D")),
    Award = factor(Award, levels = c("No", "Yes"))
  )

stopifnot(nrow(df) == 698)
dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

pos_colors <- c(C = "#0072B2", LW = "#E69F00", RW = "#009E73", D = "#CC79A7")
theme_set(theme_minimal(base_size = 12))

# Helper: format a p-value for printing
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
# Same, with the "=" sign for sentences: "p = 0.638" or "p < 0.001"
p_str <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("= %.3f", p))


# =============================================================================
# PART A: Log salary by position (H2)
#   H0: mean log salary is the same for C, LW, RW, and D
#   H1: at least one position's mean differs
# =============================================================================

# -----------------------------------------------------------------------------
# A1. One-way ANOVA
# -----------------------------------------------------------------------------
anova_fit <- aov(log_AAV ~ Pos, data = df)
anova_tab <- summary(anova_fit)[[1]]

cat("\n===== A1. One-way ANOVA: log salary ~ position =====\n")
print(anova_tab)

F_stat  <- anova_tab$`F value`[1]
p_anova <- anova_tab$`Pr(>F)`[1]
eta_sq  <- anova_tab$`Sum Sq`[1] / sum(anova_tab$`Sum Sq`)   # effect size

cat(sprintf("\nF(%d, %d) = %.2f, p %s, eta-squared = %.3f\n",
            anova_tab$Df[1], anova_tab$Df[2], F_stat, p_str(p_anova), eta_sq))
cat("eta-squared = share of the variation in log salary explained by position\n")


# -----------------------------------------------------------------------------
# A2. Tukey HSD: which pairs of positions differ?
#   diff is in log units; exp(diff) - 1 = percent difference in salary
# -----------------------------------------------------------------------------
tukey <- TukeyHSD(anova_fit, "Pos", conf.level = 0.95)

tukey_tab <- as_tibble(tukey$Pos, rownames = "Comparison") |>
  rename(Diff = diff, Lower = lwr, Upper = upr, p_adj = `p adj`) |>
  mutate(
    Pct_diff    = 100 * (exp(Diff)  - 1),
    Pct_lower   = 100 * (exp(Lower) - 1),
    Pct_upper   = 100 * (exp(Upper) - 1),
    Significant = if_else(p_adj < 0.05, "Yes", "No")
  )

cat("\n===== A2. Tukey HSD pairwise comparisons =====\n")
print(tukey_tab |> mutate(across(where(is.numeric), \(x) round(x, 3))),
      width = Inf)
write_csv(tukey_tab, "output/tukey_position.csv")


# -----------------------------------------------------------------------------
# A3. 95% confidence intervals for mean log salary at each position
#   Back-transformed with exp(): this gives the GEOMETRIC mean salary,
#   i.e. the "typical" salary on the original dollar scale.
# -----------------------------------------------------------------------------
ci_pos <- df |>
  group_by(Pos) |>
  summarise(
    n        = n(),
    Mean_log = mean(log_AAV),
    SD_log   = sd(log_AAV),
    SE       = SD_log / sqrt(n),
    t_crit   = qt(0.975, df = n - 1),
    Lower    = Mean_log - t_crit * SE,
    Upper    = Mean_log + t_crit * SE,
    .groups  = "drop"
  ) |>
  mutate(
    Typical_salary = exp(Mean_log),
    Salary_lower   = exp(Lower),
    Salary_upper   = exp(Upper)
  )

cat("\n===== A3. 95% CIs for mean log salary by position =====\n")
print(ci_pos |>
        transmute(Pos, n,
                  Mean_log = round(Mean_log, 3),
                  CI_log   = sprintf("(%.3f, %.3f)", Lower, Upper),
                  Typical_salary = dollar(round(Typical_salary, -3)),
                  CI_salary = sprintf("(%s, %s)",
                                      dollar(round(Salary_lower, -3)),
                                      dollar(round(Salary_upper, -3)))),
      width = Inf)
write_csv(ci_pos, "output/ci_position.csv")

p_ci <- ggplot(ci_pos, aes(Pos, Typical_salary, color = Pos)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = Salary_lower, ymax = Salary_upper),
                width = 0.15, linewidth = 1) +
  scale_color_manual(values = pos_colors, guide = "none") +
  scale_y_continuous(labels = label_dollar(scale = 1e-6, suffix = "M",
                                           accuracy = 0.1)) +
  labs(title = "Typical salary by position with 95% confidence intervals",
       subtitle = sprintf("Geometric mean salary; one-way ANOVA F = %.2f, p %s",
                          F_stat, p_str(p_anova)),
       x = "Position", y = "Typical salary (geometric mean)")

ggsave("figures/ci_salary_position.png", p_ci,
       width = 7, height = 4.5, dpi = 300, bg = "white")


# -----------------------------------------------------------------------------
# A4. Assumption checks
#   (1) Normal residuals:  Q-Q plot (with n = 698, the plot matters more
#       than a formal test; ANOVA is robust to mild non-normality)
#   (2) Equal variances:   Levene's test (median-centered / Brown-Forsythe),
#       done by hand so no extra package is needed
#   (3) Backups if an assumption fails:
#       Welch ANOVA (does not assume equal variances)
#       Kruskal-Wallis (does not assume normality)
# -----------------------------------------------------------------------------
cat("\n===== A4. Assumption checks =====\n")

# Equal variances: SD by group (rule of thumb: largest / smallest < 2 is fine)
sd_ratio <- max(ci_pos$SD_log) / min(ci_pos$SD_log)
cat(sprintf("Largest SD / smallest SD = %.2f (under 2 is acceptable)\n", sd_ratio))

levene <- df |>
  group_by(Pos) |>
  mutate(abs_dev = abs(log_AAV - median(log_AAV))) |>
  ungroup() |>
  aov(abs_dev ~ Pos, data = _) |>
  summary()
p_levene <- levene[[1]]$`Pr(>F)`[1]
cat(sprintf("Levene's test (median-centered): F = %.2f, p %s\n",
            levene[[1]]$`F value`[1], p_str(p_levene)))

welch <- oneway.test(log_AAV ~ Pos, data = df, var.equal = FALSE)
cat(sprintf("Welch ANOVA:     F = %.2f, p %s\n",
            welch$statistic, p_str(welch$p.value)))

kw <- kruskal.test(log_AAV ~ Pos, data = df)
cat(sprintf("Kruskal-Wallis:  chi-sq = %.2f, p %s\n",
            kw$statistic, p_str(kw$p.value)))

# Q-Q plot of ANOVA residuals
p_qq_anova <- ggplot(tibble(resid = residuals(anova_fit)), aes(sample = resid)) +
  stat_qq(alpha = 0.5) +
  stat_qq_line(color = "red") +
  labs(title = "Normal Q-Q plot of ANOVA residuals",
       subtitle = "Points close to the red line = residuals are roughly normal",
       x = "Theoretical quantiles", y = "Sample quantiles")

ggsave("figures/qq_anova_residuals.png", p_qq_anova,
       width = 6, height = 5, dpi = 300, bg = "white")


# =============================================================================
# PART B: Award / All-Star vs. no award
#   H0: mean log salary is the same for players with and without recognition
#   H1: the means differ
#   Welch's t-test (R's default) - does not assume equal variances,
#   which matters because the groups are very different sizes (84 vs 614).
# =============================================================================
tt <- t.test(log_AAV ~ Award, data = df, var.equal = FALSE, conf.level = 0.95)

# t.test reports mean(No) - mean(Yes); flip it so the difference is Yes - No
diff_log <- unname(tt$estimate[2] - tt$estimate[1])
ci_log   <- -rev(unname(tt$conf.int))

award_summary <- df |>
  group_by(Award) |>
  summarise(n = n(),
            Mean_log = mean(log_AAV),
            SD_log   = sd(log_AAV),
            Typical_salary = exp(Mean_log),
            Median_AAV     = median(AAV),
            .groups = "drop")

cat("\n===== B. Welch two-sample t-test: award vs. no award =====\n")
print(award_summary |>
        mutate(across(c(Typical_salary, Median_AAV), \(x) dollar(round(x, -3))),
               across(where(is.numeric), \(x) round(x, 3))))

cat(sprintf("\nt = %.2f, df = %.1f, p %s\n",
            abs(tt$statistic), tt$parameter, p_str(tt$p.value)))
cat(sprintf("Difference in mean log salary (Yes - No) = %.3f, 95%% CI (%.3f, %.3f)\n",
            diff_log, ci_log[1], ci_log[2]))
cat(sprintf("=> Recognized players earn about %.1fx as much (95%% CI %.1fx to %.1fx)\n",
            exp(diff_log), exp(ci_log[1]), exp(ci_log[2])))

award_test <- tibble(
  Test         = "Welch t-test, log salary by award",
  t            = abs(unname(tt$statistic)),
  df           = unname(tt$parameter),
  p_value      = tt$p.value,
  Diff_log     = diff_log,
  CI_lower_log = ci_log[1],
  CI_upper_log = ci_log[2],
  Ratio        = exp(diff_log),
  Ratio_lower  = exp(ci_log[1]),
  Ratio_upper  = exp(ci_log[2])
)
write_csv(award_test, "output/ttest_award.csv")

p_award <- ggplot(df, aes(Award, AAV, fill = Award)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) +
  geom_jitter(position = position_jitter(width = 0.15, seed = 420), alpha = 0.25, size = 0.8) +
  scale_y_log10(labels = label_dollar(scale = 1e-6, suffix = "M", accuracy = 1),
                breaks = c(1e6, 2e6, 5e6, 10e6)) +
  scale_fill_manual(values = c(No = "grey70", Yes = "#0072B2"), guide = "none") +
  labs(title = "Salary by award / All-Star recognition",
       subtitle = sprintf("Welch t = %.2f, p %s; n = %d (No), %d (Yes)",
                          abs(tt$statistic), p_str(tt$p.value),
                          award_summary$n[1], award_summary$n[2]),
       x = "Any award votes or All-Star selection", y = "Salary (log scale)")

ggsave("figures/box_salary_award.png", p_award,
       width = 6, height = 5, dpi = 300, bg = "white")


# =============================================================================
# Summary table of all tests (for the report)
# =============================================================================
summary_tests <- tibble(
  Test      = c("One-way ANOVA (position)", "Welch ANOVA (position)",
                "Kruskal-Wallis (position)", "Levene's test (equal variances)",
                "Welch t-test (award Yes - No)"),
  Stat_type = c("F", "F", "chi-sq", "F", "t"),
  Statistic = round(c(F_stat, unname(welch$statistic), unname(kw$statistic),
                      levene[[1]]$`F value`[1], abs(unname(tt$statistic))), 2),
  p_value   = c(p_anova, welch$p.value, kw$p.value, p_levene, tt$p.value),
  p_display = fmt_p(p_value),
  CI_lower  = c(rep(NA_real_, 4), round(ci_log[1], 3)),   # award test only:
  CI_upper  = c(rep(NA_real_, 4), round(ci_log[2], 3))    # difference in mean log AAV
)

cat("\n===== Summary of tests =====\n")
print(summary_tests)
write_csv(summary_tests, "output/summary_tests.csv")

message("\nTables saved to output/, plots saved to figures/")
