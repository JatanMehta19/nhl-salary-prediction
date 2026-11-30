# Predicting NHL Skater Salaries
MTH 420 — Jatan Mehta, Gavin Young, Fahim Islam

Research question: Which performance statistics and characteristics predict the annual contract value of NHL skaters with at least 20 games in 2024-25?

Data: https://www.kaggle.com/datasets/natenadeau/nhl-2024-25-statscontacts . The raw file is preserved. `data/contract_verification.csv` documents three verified season-specific corrections. The original script also corrects a same-name player mismatch. Other contracts are not independently verified; the outcome is recorded AAV, not cash salary. Estimated ELC is descriptive only because it partly uses AAV.

## Reproduce
Open `Math_Final_Project.Rproj`. In the RStudio Console, run `renv::restore()` after the lockfile has been updated and committed, then `source("run_all.R")`. Render using `rmarkdown::render("markdown.Rmd")` (PDF requires LaTeX). The original five scripts and new visualization script run in order; the verification script checks outputs and recomputes selected metrics. Do not reuse the older output tables after editing the models.

## Methods
Descriptive analysis, inference (ANOVA, Tukey and Welch t-test), full 17-predictor model, AIC/VIF-reduced model, position interactions, residual diagnostics, fixed 70/30 validation with training-only selection and smearing, and logistic regression above $3M on the same test set. Contract length is a contract characteristic, not a pure performance measure; classification includes a comparison toggling it. Full-data inferences after selection are exploratory.
