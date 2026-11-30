# Final presentation figure: scoring and salary by position.
# Run after 04_regression.R (reads output/biggest_misses_test_set.csv).
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(ggrepel)
  library(scales)
})

df <- read_csv("data/clean_stats.csv", show_col_types = FALSE) |>
  mutate(Pos = factor(Pos, levels = c("C", "LW", "RW", "D")))   # legend order
misses <- read_csv("output/biggest_misses_test_set.csv", show_col_types = FALSE)
keys <- bind_rows(slice_max(misses, Error_log, n = 1, with_ties = FALSE),
                  slice_min(misses, Error_log, n = 1, with_ties = FALSE)) |>
  select(Player.name, Age)
labels <- df |> filter(Player.name %in% c("Connor McDavid", "Leon Draisaitl")) |>
  bind_rows(semi_join(df, keys, by = c("Player.name", "Age"))) |>
  distinct(Player.name, Age, .keep_all = TRUE)

p <- ggplot(df, aes(PPG_rate, AAV, color = Pos)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  geom_point(data = labels, size = 3.5) +
  geom_text_repel(data = labels, aes(label = Player.name), seed = 420,
                  max.overlaps = Inf, show.legend = FALSE) +
  scale_color_manual(values = c(C = "#0072B2", LW = "#E69F00",
                               RW = "#009E73", D = "#CC79A7")) +
  scale_y_log10(breaks = c(1e6, 3e6, 5e6, 10e6),
                labels = label_dollar(scale = 1e-6, suffix = "M", accuracy = 1)) +
  labs(title = "What Drives NHL Skater Salaries?",
       subtitle = paste(nrow(df), "skaters | 2024-25 performance"),
       x = "Points per game", y = "Most recent contract AAV (log scale)",
       color = "Position", caption = "Source: NHL 2024-25 Stats/Contracts. Lines show unadjusted log-linear fits.") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
print(p)
ggsave("figures/final_salary_visualization.png", p, width = 11, height = 7,
       dpi = 300, bg = "white")
