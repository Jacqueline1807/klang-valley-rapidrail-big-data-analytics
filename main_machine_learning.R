# KD44103 | Group 7 | Member 3
# From the BDA project root, run source("main_machine_learning.R")
# Use with the accompanying scripts. Existing results are backed up first.

local({
  scripts <- file.path("02_code", "machine_learning", c(
    "02_data_inspection.R",
    "03_04_model_preparation.R",
    "05_multiple_linear_regression.R",
    "06_xgboost_regression.R",
    "07_model_comparison.R",
    "08_model_interpretation.R"
  ))

  inputs <- c(
    "01_data/processed/rapidrail_integrated_station_daily_2023_2026.parquet",
    "04_documentation/data_dictionary/rapidrail_integrated_feature_dictionary.csv"
  )
  required <- c(scripts, inputs)
  missing_files <- required[!file.exists(required)]
  if (length(missing_files)) {
    stop("Check the project root. Missing files:\n", paste(missing_files, collapse = "\n"))
  }

  packages <- c("arrow", "ggplot2", "xgboost")
  missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Install these packages first: ", paste(missing_packages, collapse = ", "))
  }

  output <- "03_outputs/machine_learning"
  if (dir.exists(output)) {
    backup <- tempfile("machine_learning_backup_", tmpdir = "03_outputs")
    if (!file.rename(output, backup)) stop("Could not back up existing results. Run cancelled.")
    message("Previous results saved in ", backup)
  }

  for (i in seq_along(scripts)) {
    message("[", i, "/", length(scripts), "] Running ", basename(scripts[i]))
    source(scripts[i], local = new.env(parent = globalenv()))
  }
  message("All six scripts completed. Results are in ", output)
})
