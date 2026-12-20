# ==========================================
# MEMBER 2 - COMPLETE ANALYTICAL PIPELINE
# In the group repository, run source("main_data_analysis.R") from the root instead.
# Run from this folder:
#   Rscript --vanilla main_member2.R
# or in RStudio (open RapidRail_Member2.Rproj): source("main_member2.R")
# Optional: run only some phases, e.g.  Rscript main_member2.R 33 34
# (phase 30 always runs first because later phases need its objects)
# ==========================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.

scripts <- c(
  "30_setup_and_validation.R",            # environment, data understanding, validation, populations
  "31_spark_sql.R",                       # Apache Spark SQL + Spark-vs-R cross-check
  "32_descriptive_temporal.R",            # descriptive, temporal, STL / ACF
  "33_spatial_spatiotemporal.R",          # rankings, maps, growth, Moran's I / LISA
  "34_disruption.R",                      # coverage, categories, exposure, relationships
  "35_statistics_sensitivity.R",          # fixed-effects models, sensitivity
  "36_export_and_validation.R"            # exports, manifest, final validation
)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) {
  wanted <- unique(c("30", args))
  scripts <- scripts[substr(scripts, 1, 2) %in% wanted]
}

dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
execution_log <- data.frame(script = character(), status = character(),
                            elapsed_seconds = numeric(), details = character())

for (script in scripts) {
  script_path <- file.path("scripts", script)
  start_time <- Sys.time()
  message("\n==== Running: ", script, " ====")

  result <- tryCatch({
    if (script == "31_spark_sql.R" && !analysis_config$run_spark) {
      "SKIPPED"
    } else if (script == "31_spark_sql.R" && !spark_ready()) {
      log_note("Spark SQL SKIPPED: winutils.exe not found - see README 'Enabling Spark on Windows'.")
      "SKIPPED (winutils.exe missing)"
    } else {
      source(script_path, local = FALSE)
      "SUCCESS"
    }
  }, error = function(e) paste("FAILED:", conditionMessage(e)))

  elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  execution_log <- rbind(execution_log, data.frame(
    script = script,
    status = if (startsWith(result, "FAILED")) "FAILED" else result,
    elapsed_seconds = round(elapsed, 1),
    details = result
  ))
  write.csv(execution_log, "outputs/logs/execution_log.csv", row.names = FALSE)

  if (startsWith(result, "FAILED")) stop(paste(script, result))
}

message("\nPipeline finished. Review outputs/logs/execution_log.csv and final_validation.txt")
