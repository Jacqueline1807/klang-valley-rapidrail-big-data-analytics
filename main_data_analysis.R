# KD44103 | Group 7 | Member 2 (Data Analyst)
# From the BDA project root, run source("main_data_analysis.R")
# Runs the data analysis pipeline in data_analysis_code/ (Spark SQL, EDA,
# spatiotemporal analysis, statistics), then the report figures.
# Results are written to data_analysis_code/outputs/.
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.

local({
  inputs <- c(
    "01_data/processed/rapidrail_integrated_station_daily_2023_2026.parquet",
    "04_documentation/data_dictionary/rapidrail_integrated_feature_dictionary.csv",
    "01_data/reference/rapidrail_integrated_predictor_groups.rds",
    "03_outputs/audit/rapidrail_final_integration_audit.rds"
  )
  missing_files <- c(inputs, "data_analysis_code/main_member2.R")
  missing_files <- missing_files[!file.exists(missing_files)]
  if (length(missing_files)) {
    stop("Check the project root. Missing files:\n", paste(missing_files, collapse = "\n"))
  }

  packages <- c("arrow", "dplyr", "tidyr", "ggplot2", "lubridate", "scales", "sf", "spdep",
                "fixest", "broom", "digest", "patchwork")
  missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Install these packages first: ", paste(missing_packages, collapse = ", "))
  }

  project_root <- setwd("data_analysis_code")
  tryCatch({
    source("main_member2.R", local = new.env(parent = globalenv()))
    message("\n==== Running: scripts/report_figure_weekly_and_stations.R ====")
    source("scripts/report_figure_weekly_and_stations.R", local = new.env(parent = globalenv()))
    message("Data analysis completed. Results are in data_analysis_code/outputs")
  }, finally = setwd(project_root))
})
