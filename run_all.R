# Execute from the RStudio project root.
stopifnot(file.exists("Math_Final_Project.Rproj"), file.exists("raw_stats.csv"))
for (script in c("01_clean_data.R", "02_descriptive.R", "03_inference.R",
                 "04_regression.R", "05_classification.R", "06_visualization.R")) {
  cat("\nRunning", script, "\n")
  source(script, local = new.env(parent = globalenv()))
}
source("verify_project.R", local = new.env(parent = globalenv()))
cat("\nAll analysis and automated checks completed.\n")
