# Predicting NHL Skater Salaries
MTH 420 — Jatan Mehta, Gavin Young, Fahim Islam

Research question: Which performance statistics and characteristics predict the annual contract value (AAV) of NHL skaters with at least 20 games in 2024-25?

Data: https://www.kaggle.com/datasets/natenadeau/nhl-2024-25-statscontacts . Save it in the project root as `raw_stats.csv` (git-ignored). AAV is each player's most recent contract in the dataset, for every player, so one consistent rule applies; some of these contracts were signed after 2024-25. One same-name contract mismatch (Elias Pettersson, D) is corrected. The entry-level contract (ELC) flag was checked against each player's contract: 46 verified ELC players.

## Reproduce
Open `Math_Final_Project.Rproj`. In the RStudio Console, run `renv::restore()`, then `source("run_all.R")`. That runs the six scripts below in order and then `verify_project.R`, which re-checks the data, the train/test split and the reported metrics. To run them by hand, use this order:

1. `01_clean_data.R` — cleaning; writes `data/clean_stats.csv`
2. `02_descriptive.R` — summary tables and plots
3. `03_inference.R` — ANOVA, Tukey, Welch t-test
4. `04_regression.R` — regression, hypothesis tests, validation (writes the train/test split used by 05)
5. `05_classification.R` — logistic regression (run after 04)
6. `06_visualization.R` — final presentation figure (run after 04)

Then render the report with `rmarkdown::render("markdown.Rmd")` (PDF requires LaTeX). Re-run the scripts before rendering after any model change; the report reads the tables in `output/`.

## Methods
Descriptive analysis; inference (ANOVA, Tukey, Welch t-test); full model with the 17 proposal predictors plus ELC; stepwise AIC and VIF-reduced model; position interactions; residual diagnostics; fixed 70/30 validation with training-only selection and smearing; logistic regression for AAV above $3M on the same test set (ELC excluded there because it separates the classes perfectly). Contract length is a contract characteristic, not a pure performance measure; classification includes a comparison toggling it. Full-data inferences after selection are exploratory.
