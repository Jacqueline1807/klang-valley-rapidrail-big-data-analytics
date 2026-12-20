# =============================================================
# 36_export_and_validation.R
# Phase 7 - Export results and final validation
# Merged from original scripts: 47_export_results.R 48_final_validation.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 47_export_results
# #############################################################
# =============================================================
# Script 47 - Export analytical results
# Most tables are already saved by the scripts that create them;
# this script adds the combined exports, model objects, matrices,
# GeoPackage, metadata and an output manifest.
# =============================================================

# ---- 24.1 Short-name copies of the main tables (report-friendly) ---
tables_to_export <- list(
  "analytical_populations.csv"   = population_summary,
  "ridership_statistics.csv"     = ridership_summary,
  "daily_trends.csv"             = daily_trend,
  "monthly_trends.csv"           = monthly_trend,
  "station_profiles.csv"         = station_summary,
  "report_coverage.csv"          = monthly_report_coverage,
  "report_group_summary.csv"     = report_group_summary,
  "primary_association_results.csv" = primary_results,
  "annual_coverage.csv"          = annual_coverage
)
for (filename in names(tables_to_export)) save_table(tables_to_export[[filename]], filename)

# ---- 24.2 Statistical objects --------------------------------------
write.csv(pearson_matrix, "outputs/statistics/pearson_correlations.csv")
write.csv(spearman_matrix, "outputs/statistics/spearman_correlations.csv")
write.csv(correlation_pair_counts, "outputs/statistics/correlation_pair_counts.csv")
saveRDS(list(poisson_sensitivity_model = poisson_sensitivity_model,
             any_report_model = any_report_model,
             holiday_sensitivity_model = holiday_sensitivity_model,
             primary_date_fe_model = primary_date_fe_model),
        "outputs/statistics/sensitivity_models.rds")

# Publication-style regression table (text) for the report appendix
etable_text <- etable(calendar_model, primary_report_model, local_exposure_model,
                      multimodal_model, regional_model,
                      headers = c("A Calendar", "B Primary", "C1 Local", "D Rail x Bus", "E Regional"))
capture.output(print(etable_text), file = "outputs/statistics/association_models_table.txt")

# ---- 24.3 Geospatial output ----------------------------------------
st_write(station_sf, "outputs/maps/station_demand.gpkg", delete_dsn = TRUE, quiet = TRUE)

# ---- 24.4 Metadata --------------------------------------------------
capture.output(sessionInfo(), file = "outputs/logs/session_info.txt")
dput(analysis_config, file = "outputs/logs/analysis_configuration.txt")

# ---- 24.5 Output manifest ------------------------------------------
output_files <- list.files("outputs", recursive = TRUE, full.names = TRUE)
output_manifest <- data.frame(path = output_files, size_bytes = file.info(output_files)$size)
save_table(output_manifest, "output_manifest.csv")
log_note("Script 47: ", nrow(output_manifest), " output files listed in output_manifest.csv")


# #############################################################
# PART: 48_final_validation
# #############################################################
# =============================================================
# Script 48 - Final validation
# Verify the analysis is complete, consistent and reproducible.
# =============================================================

final_checks <- list()
fcheck <- function(name, ok) final_checks[[length(final_checks) + 1]] <<- data.frame(check = name, passed = isTRUE(ok))

# ---- 25.1 Population consistency -----------------------------------
fcheck("Raw rows = 221,116", nrow(rapidrail_raw) == analysis_config$expected_rows)
fcheck("Eligible rows = 200,554", nrow(rapidrail_eda) == analysis_config$expected_eligible_rows)
fcheck("All EDA rows eligible", all(rapidrail_eda$eligible_for_modelling))
fcheck("All disruption rows in common report period", all(rapidrail_disruption$in_common_report_period))

# ---- 25.2 Aggregates reconcile -------------------------------------
eligible_total <- sum(rapidrail_eda$daily_ridership)
fcheck("Daily totals reconcile", isTRUE(all.equal(eligible_total, sum(daily_trend$total_ridership))))
fcheck("Station totals reconcile", isTRUE(all.equal(eligible_total, sum(station_summary$total_ridership))))
fcheck("Line totals reconcile", isTRUE(all.equal(eligible_total, sum(line_summary$total_ridership))))
fcheck("Monthly totals reconcile", isTRUE(all.equal(eligible_total, sum(monthly_trend$total_monthly_trips))))

# ---- 25.3 Balanced panel completeness ------------------------------
balanced_check <- rapidrail_balanced %>% count(origin, year)
fcheck("Balanced panel non-empty", nrow(rapidrail_balanced) > 0)
fcheck("Balanced panel complete (280 days x 4 years)", all(balanced_check$n == expected_days_per_year) &&
         all(table(balanced_check$origin) == length(comparison_years)))

# ---- 25.5 Required outputs exist -----------------------------------
required_outputs <- c(
  "outputs/tables/analytical_populations.csv", "outputs/tables/ridership_statistics.csv",
  "outputs/tables/annual_comparable.csv", "outputs/tables/annual_balanced.csv",
  "outputs/tables/station_profiles.csv", "outputs/tables/report_group_summary.csv",
  "outputs/tables/primary_association_results.csv", "outputs/tables/association_model_results.csv",
  "outputs/tables/robustness_summary.csv",
  "outputs/figures/04_daily_ridership_trend.png", "outputs/figures/08_STL_decomposition.png",
  "outputs/figures/09_ridership_acf.png", "outputs/figures/13_station_month_heatmap.png",
  "outputs/figures/14_disruption_categories.png", "outputs/figures/16b_adjusted_coefficients.png",
  "outputs/figures/19_sensitivity_comparison.png",
  "outputs/maps/station_demand_map.png", "outputs/maps/annual_station_demand_maps.png",
  "outputs/maps/station_growth_map.png", "outputs/maps/station_disruption_exposure_map.png"
)
if (analysis_config$run_spatial_statistics) required_outputs <- c(required_outputs, "outputs/maps/lisa_cluster_map.png")
if (analysis_config$run_spark && spark_ready()) required_outputs <- c(required_outputs, "outputs/tables/spark_r_validation_summary.csv")

output_validation <- data.frame(file = required_outputs, exists = file.exists(required_outputs))
output_validation$size_bytes <- file.info(required_outputs)$size
save_table(output_validation, "final_output_validation.csv")
fcheck("All required outputs exist and are non-empty",
       all(output_validation$exists) && all(output_validation$size_bytes > 0, na.rm = TRUE))

final_check_table <- bind_rows(final_checks)
save_table(final_check_table, "final_validation_checks.csv")
print(final_check_table)
stopifnot(all(final_check_table$passed))

# ---- 25.6 Validation evidence (only written after checks pass) -----
writeLines(c(
  "Member 2 analytical validation completed.",
  paste("Timestamp:", Sys.time()),
  paste("Integrated rows:", nrow(rapidrail_raw)),
  paste("Eligible rows:", nrow(rapidrail_eda)),
  paste("Disruption rows:", nrow(rapidrail_disruption)),
  paste("Balanced rows:", nrow(rapidrail_balanced), "(", length(balanced_station_ids), "stations )"),
  paste("Spark SQL:", if (analysis_config$run_spark && spark_ready()) "run and cross-checked" else "skipped (winutils.exe missing)"),
  paste("Checks passed:", sum(final_check_table$passed), "/", nrow(final_check_table))
), "outputs/logs/final_validation.txt")
