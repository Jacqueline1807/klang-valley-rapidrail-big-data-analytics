
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: main_data_engineering.R
# Purpose: Execute the complete data engineering pipeline
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================


# 1. Define pipeline execution order -----------------------

pipeline_scripts <- c(
  
  # Environment setup
  "02_code/setup/00_setup.R",
  
  # Data ingestion
  "02_code/ingestion/01_rapidrail_ingestion.R",
  "02_code/ingestion/02_holiday_ingestion.R",
  "02_code/ingestion/03_gtfs_rail_ingestion.R",
  "02_code/ingestion/04_gtfs_rapid_bus_ingestion.R",
  "02_code/ingestion/05_gtfs_mrt_feeder_ingestion.R",
  "02_code/ingestion/06_disruption_ingestion.R",
  
  # Data preprocessing
  "02_code/preprocessing/07_disruption_preverification.R",
  "02_code/preprocessing/08_manual_verification_preparation.R",
  "02_code/preprocessing/09_manual_verification_processing.R",
  "02_code/preprocessing/10_disruption_date_normalisation.R",
  "02_code/preprocessing/11_disruption_text_url_normalisation.R",
  "02_code/preprocessing/12_disruption_deduplication.R",
  "02_code/preprocessing/13_disruption_evidence_screening.R",
  "02_code/preprocessing/14_rapidrail_preprocessing.R",
  "02_code/preprocessing/15_gtfs_preprocessing.R",
  
  # Data processing and feature engineering
  "02_code/processing/16_rapidrail_aggregation.R",
  "02_code/processing/17_disruption_entity_extraction.R",
  "02_code/processing/18_gtfs_route_stop_mapping.R",
  "02_code/processing/19_gtfs_historical_route_reference.R",
  "02_code/processing/20_rail_station_crosswalk.R",
  "02_code/processing/21_bus_rail_spatial_connectivity.R",
  "02_code/processing/22_bus_rail_connectivity_integration.R",
  "02_code/processing/23_disruption_station_entity_extraction.R",
  "02_code/processing/24_disruption_bus_stop_extraction.R",
  "02_code/processing/25_disruption_geographical_exposure.R",
  "02_code/processing/26_disruption_temporal_eligibility.R",
  "02_code/processing/27_disruption_daily_feature_engineering.R",
  "02_code/processing/28_disruption_publication_aware_features.R",
  
  # Final dataset integration
  "02_code/integration/29_rapidrail_final_integration.R"
)


# 2. Validate project structure ---------------------------

# Confirm that execution starts from the project root.

stopifnot(
  dir.exists("01_data"),
  dir.exists("02_code"),
  dir.exists("03_outputs"),
  dir.exists("04_documentation")
)

# Identify missing scripts before starting the pipeline.

missing_scripts <- pipeline_scripts[
  !file.exists(pipeline_scripts)
]

if (length(missing_scripts) > 0L) {
  stop(
    "Missing pipeline scripts:\n",
    paste(missing_scripts, collapse = "\n")
  )
}

stopifnot(
  length(pipeline_scripts) == 30L,
  anyDuplicated(pipeline_scripts) == 0L
)


# 3. Validate manually collected input files ---------------

# Manual verification is a required human-reviewed input.
# The pipeline must not generate or replace verified evidence.

required_manual_files <- c(
  "01_data/manual/PublicHoliday_Malaysia_2023_Nov2026.xlsx",
  "01_data/manual/disruption_manual_verification (done).xlsx"
)

missing_manual_files <- required_manual_files[
  !file.exists(required_manual_files)
]

if (length(missing_manual_files) > 0L) {
  stop(
    "Missing manual input files:\n",
    paste(missing_manual_files, collapse = "\n")
  )
}

stopifnot(
  dir.exists("01_data/raw/disruption_raw")
)


# 4. Check script syntax before execution ------------------

# Parse every script without executing it.
# This detects syntax errors before expensive processing begins.

for (script in pipeline_scripts) {
  
  tryCatch(
    parse(file = script),
    error = function(e) {
      stop(
        "Syntax error in ", script, ":\n",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}

message("All pipeline scripts passed syntax validation.")


# 5. Initialise execution log -----------------------------

dir.create(
  "03_outputs/logs",
  recursive = TRUE,
  showWarnings = FALSE
)

pipeline_start <- Sys.time()

execution_log_file <- file.path(
  "03_outputs/logs",
  paste0(
    "pipeline_execution_",
    format(pipeline_start, "%Y%m%d_%H%M%S"),
    ".csv"
  )
)

execution_log <- data.frame(
  script = character(),
  started_at = character(),
  completed_at = character(),
  elapsed_seconds = numeric(),
  status = character(),
  error_message = character(),
  stringsAsFactors = FALSE
)


# 6. Execute pipeline sequentially ------------------------

# Use the same R session so Spark connections and temporary
# Spark views remain available to dependent scripts.

for (i in seq_along(pipeline_scripts)) {
  
  script <- pipeline_scripts[i]
  script_start <- Sys.time()
  
  message("\n========================================")
  message("SCRIPT ", i, " OF ", length(pipeline_scripts))
  message(script)
  message("========================================")
  
  result <- tryCatch(
    {
      source(
        script,
        local = .GlobalEnv,
        echo = FALSE,
        chdir = FALSE
      )
      
      list(
        status = "Success",
        error_message = ""
      )
    },
    
    error = function(e) {
      list(
        status = "Failed",
        error_message = conditionMessage(e)
      )
    }
  )
  
  script_end <- Sys.time()
  
  elapsed_seconds <- as.numeric(
    difftime(
      script_end,
      script_start,
      units = "secs"
    )
  )
  
  execution_log <- rbind(
    execution_log,
    data.frame(
      script = script,
      started_at = format(script_start),
      completed_at = format(script_end),
      elapsed_seconds = round(elapsed_seconds, 2),
      status = result$status,
      error_message = result$error_message
    )
  )
  
  # Save the log after every script so completed stages
  # remain documented even if a later stage fails.
  
  write.csv(
    execution_log,
    execution_log_file,
    row.names = FALSE
  )
  
  if (result$status == "Failed") {
    stop(
      "Pipeline stopped at: ", script,
      "\nReason: ", result$error_message,
      "\nExecution log: ", execution_log_file,
      call. = FALSE
    )
  }
  
  message(
    "Completed in ",
    round(elapsed_seconds, 2),
    " seconds."
  )
  
  gc(verbose = FALSE)
}


# 7. Validate final pipeline outputs ----------------------

final_output_files <- c(
  paste0(
    "01_data/processed/",
    "rapidrail_integrated_station_daily_2023_2026.parquet"
  ),
  paste0(
    "04_documentation/data_dictionary/",
    "rapidrail_integrated_feature_dictionary.csv"
  ),
  paste0(
    "01_data/reference/",
    "rapidrail_integrated_predictor_groups.rds"
  ),
  paste0(
    "03_outputs/audit/",
    "rapidrail_final_integration_audit.rds"
  )
)

stopifnot(
  all(file.exists(final_output_files)),
  all(file.info(final_output_files)$size > 0),
  all(execution_log$status == "Success")
)


# 8. Print execution summary ------------------------------

pipeline_end <- Sys.time()

total_minutes <- as.numeric(
  difftime(
    pipeline_end,
    pipeline_start,
    units = "mins"
  )
)

print(execution_log)

message("\n========================================")
message("PIPELINE COMPLETED SUCCESSFULLY")
message("========================================")
message("Scripts completed: ", nrow(execution_log))
message("Total execution time: ", round(total_minutes, 2), " minutes")
message("Execution log: ", execution_log_file)
message("Final dataset ready for exploratory data analysis.")
