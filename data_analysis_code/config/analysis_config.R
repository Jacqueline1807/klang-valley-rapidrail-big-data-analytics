# =============================================================
# Central configuration for the Member 2 analytical pipeline.
# Every script reads its settings from here, so no script
# hardcodes its own dates, thresholds or seeds.
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.

analysis_config <- list(

  study_start = as.Date("2023-01-01"),
  study_end   = as.Date("2026-10-07"),

  # Expected values from Member 1's handover (checked in script 32)
  expected_rows             = 221116L,
  expected_cols             = 280L,
  expected_stations         = 166L,
  expected_dates            = 1376L,
  expected_operational_rows = 201214L,
  expected_eligible_rows    = 200554L,


  top_n_stations  = 10L,
  seasonal_period = 7L,
  lag_days        = c(1L, 7L, 14L, 28L),

  sparsity_thresholds = c(0.95, 0.99, 1),
  significance_level  = 0.05,
  confidence_level    = 0.95,

  # Exploratory screening rules (documented, not universal rules)
  min_corr_pairs        = 30L,
  min_category_exposed  = 30L,
  min_category_stations = 5L,
  min_category_dates    = 5L,
  redundancy_threshold  = 0.95,

  random_seed   = 42L,
  figure_dpi    = 300,
  figure_width  = 12,
  figure_height = 7,

  run_spark                  = TRUE,
  run_spatial_statistics     = TRUE,
  run_report_window_analysis = TRUE,

  # Spark runs locally with Java 17 (Spark 3.5 does not support Java 22)
  spark_version = "3.5",
  # Uses the computer's JAVA_HOME when it is set; otherwise the JDK 17 path used for this project
  java_home     = if (nzchar(Sys.getenv("JAVA_HOME"))) Sys.getenv("JAVA_HOME") else
                    "C:/Program Files/Eclipse Adoptium/jdk-17.0.21.10002-hotspot"

)

# Input files: this project's own data/ folder, or the group repository's
# folders one level up (when this folder is data_analysis_code/ in the repository).
input_path <- function(file) {
  local_copy <- file.path("data", file)
  if (file.exists(local_copy)) return(local_copy)
  repository_folders <- c(
    rapidrail_integrated_station_daily_2023_2026.parquet = "../01_data/processed",
    rapidrail_integrated_feature_dictionary.csv          = "../04_documentation/data_dictionary",
    rapidrail_integrated_predictor_groups.rds            = "../01_data/reference",
    rapidrail_final_integration_audit.rds                = "../03_outputs/audit"
  )
  file.path(repository_folders[[file]], file)
}
