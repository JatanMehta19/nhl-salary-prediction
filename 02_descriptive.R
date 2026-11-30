# =============================================================================
# MTH 420 Final Project: Predicting NHL Skater Salaries
# 02_descriptive.R: descriptive statistics and exploratory plots
#
# Input:  data/clean_stats.csv  (from 01_clean_data.R)
# Output: output/*.csv          summary tables
#         figures/*.png         plots
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(scales)
})

df <- read_csv("data/clean_stats.csv", show_col_types = FALSE) |>
  mutate(
    Pos        = factor(Pos, levels = c("C", "LW", "RW", "D")),
    Conference = factor(Conference),
    Award      = factor(Award, levels = c("No", "Yes"))
  )

stopifnot(nrow(df) == 698)

dir.create("output",  showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# The 14 continuous predictors (plus raw and log salary) used in the analysis
continuous_vars <- c("AAV", "log_AAV", "Age", "GP", "PPG_rate", "G", "A",
                     "+/-", "PIM", "SOG", "ATOI.min", "BLK", "HIT", "TAKE",
                     "GIVE", "Length")

# Colors for positions (colorblind-safe Okabe-Ito palette)
pos_colors <- c(C = "#0072B2", LW = "#E69F00", RW = "#009E73", D = "#CC79A7")

theme_set(theme_minimal(base_size = 12))


# -----------------------------------------------------------------------------
# 1. Summary table for continuous variables
# -----------------------------------------------------------------------------
summary_continuous <- df |>
  select(all_of(continuous_vars)) |>
  pivot_longer(everything(), names_to = "Variable", values_to = "value") |>
  group_by(Variable) |>
  summarise(
    n      = n(),
    Mean   = mean(value),
    SD     = sd(value),
    Min    = min(value),
    Q1     = quantile(value, 0.25),
    Median = median(value),
    Q3     = quantile(value, 0.75),
    Max    = max(value),
    .groups = "drop"
  ) |>
  arrange(match(Variable, continuous_vars))

cat("\n===== Continuous variables =====\n")
print(summary_continuous |> mutate(across(where(is.numeric), \(x) round(x, 2))),
      n = Inf, width = Inf)
write_csv(summary_continuous, "output/summary_continuous.csv")


# -----------------------------------------------------------------------------
# 2. Counts for categorical variables
# -----------------------------------------------------------------------------
count_table <- function(data, var) {
  data |>
    count({{ var }}) |>
    mutate(Proportion = round(n / sum(n), 3))
}

cat("\n===== Position =====\n");   print(count_table(df, Pos))
cat("\n===== Conference =====\n"); print(count_table(df, Conference))
cat("\n===== Award / All-Star =====\n"); print(count_table(df, Award))
cat("\n===== Position x Conference =====\n")
print(table(df$Pos, df$Conference))

bind_rows(
  count_table(df, Pos)        |> rename(Level = Pos)        |> mutate(Variable = "Position",   Level = as.character(Level)),
  count_table(df, Conference) |> rename(Level = Conference) |> mutate(Variable = "Conference", Level = as.character(Level)),
  count_table(df, Award)      |> rename(Level = Award)      |> mutate(Variable = "Award",      Level = as.character(Level))
) |>
  select(Variable, Level, n, Proportion) |>
  write_csv("output/summary_categorical.csv")


# -----------------------------------------------------------------------------
# 3. Salary by position
# -----------------------------------------------------------------------------
salary_by_pos <- df |>
  group_by(Pos) |>
  summarise(
    n               = n(),
    Mean_AAV        = mean(AAV),
    Median_AAV      = median(AAV),
    SD_AAV          = sd(AAV),
    Min_AAV         = min(AAV),
    Max_AAV         = max(AAV),
    Mean_log_AAV    = mean(log_AAV),
    Mean_PPG        = mean(PPG_rate),
    Mean_ATOI       = mean(ATOI.min),
    .groups = "drop"
  )

cat("\n===== Salary by position =====\n")
print(salary_by_pos |>
        mutate(across(ends_with("AAV") & !starts_with("Mean_log"), dollar),
               across(where(is.numeric), \(x) round(x, 2))),
      width = Inf)
write_csv(salary_by_pos, "output/salary_by_position.csv")

# Skewness check (the reason for using log salary)
skew <- function(x) mean((x - mean(x))^3) / sd(x)^3
cat("\nSkewness of AAV:     ", round(skew(df$AAV), 2),
    "\nSkewness of log(AAV):", round(skew(df$log_AAV), 2), "\n")


# -----------------------------------------------------------------------------
# 4. Salary histograms: before and after the log
# -----------------------------------------------------------------------------
p_hist_raw <- ggplot(df, aes(AAV)) +
  geom_histogram(bins = 30, fill = "grey40", color = "white") +
  scale_x_continuous(labels = label_dollar(scale = 1e-6, suffix = "M")) +
  labs(title = "Salary (AAV) is right-skewed",
       subtitle = paste0("Skewness = ", round(skew(df$AAV), 2)),
       x = "Average annual value", y = "Number of players")

p_hist_log <- ggplot(df, aes(log_AAV)) +
  geom_histogram(bins = 30, fill = "grey40", color = "white") +
  labs(title = "Log salary is closer to symmetric",
       subtitle = paste0("Skewness = ", round(skew(df$log_AAV), 2)),
       x = "log(Average annual value)", y = "Number of players")

ggsave("figures/hist_salary_raw.png", p_hist_raw, width = 7, height = 4.5, dpi = 300, bg = "white")
ggsave("figures/hist_salary_log.png", p_hist_log, width = 7, height = 4.5, dpi = 300, bg = "white")


# -----------------------------------------------------------------------------
# 5. Boxplots of log salary by position
# -----------------------------------------------------------------------------
p_box <- ggplot(df, aes(Pos, log_AAV, fill = Pos)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) +
  geom_jitter(position = position_jitter(width = 0.15, seed = 420), alpha = 0.25, size = 0.8) +
  scale_fill_manual(values = pos_colors, guide = "none") +
  scale_y_continuous(
    sec.axis = sec_axis(~ exp(.), name = "Salary",
                        breaks = c(1e6, 2e6, 5e6, 10e6),
                        labels = label_dollar(scale = 1e-6, suffix = "M"))
  ) +
  labs(title = "Log salary by position",
       x = "Position", y = "log(Average annual value)")

ggsave("figures/box_logsalary_position.png", p_box, width = 7, height = 5, dpi = 300, bg = "white")


# -----------------------------------------------------------------------------
# 6. Points per game vs. salary, colored by position, line per position
# -----------------------------------------------------------------------------
p_scatter <- ggplot(df, aes(PPG_rate, AAV, color = Pos)) +
  geom_point(alpha = 0.5, size = 1.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1) +
  scale_y_log10(labels = label_dollar(scale = 1e-6, suffix = "M", accuracy = 1),
                breaks = c(1e6, 2e6, 5e6, 10e6)) +
  scale_color_manual(values = pos_colors) +
  labs(title = "Points per game vs. salary",
       subtitle = "Salary on a log scale; one fitted line per position",
       x = "Points per game", y = "Average annual value", color = "Position")

ggsave("figures/scatter_ppg_salary.png", p_scatter, width = 8, height = 5.5, dpi = 300, bg = "white")


# -----------------------------------------------------------------------------
# 7. Correlation heatmap of the continuous predictors (+ log salary)
# -----------------------------------------------------------------------------
heat_vars <- setdiff(continuous_vars, "AAV")   # use log salary, not raw
cor_mat <- cor(df[heat_vars])

cat("\n===== Correlation with log salary =====\n")
print(sort(round(cor_mat[, "log_AAV"], 2), decreasing = TRUE))
write_csv(as_tibble(round(cor_mat, 3), rownames = "Variable"),
          "output/correlation_matrix.csv")

cor_long <- as_tibble(cor_mat, rownames = "Var1") |>
  pivot_longer(-Var1, names_to = "Var2", values_to = "r") |>
  mutate(Var1 = factor(Var1, levels = heat_vars),
         Var2 = factor(Var2, levels = rev(heat_vars)))

p_heat <- ggplot(cor_long, aes(Var1, Var2, fill = r)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.6) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Correlations among continuous variables",
       x = NULL, y = NULL, fill = "r") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank())

ggsave("figures/heatmap_correlations.png", p_heat, width = 9, height = 8, dpi = 300, bg = "white")

message("\nTables saved to output/, plots saved to figures/")



# ELC status (verified entry-level contract, from 01_clean_data.R)
elc_summary <- df |> group_by(ELC) |>
  summarise(Count = n(), Mean_AAV = mean(AAV), Median_AAV = median(AAV),
            Mean_PPG = mean(PPG_rate), Mean_Age = mean(Age), .groups = "drop") |>
  mutate(Percentage = 100 * Count / sum(Count))
print(elc_summary)
write_csv(elc_summary, "output/summary_elc.csv")