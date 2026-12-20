# =============================================================
# 30_setup_and_validation.R
# Phase 1 - Environment, data understanding, quality validation, analytical populations
# Merged from original scripts: 30_environment_setup.R 31_data_understanding.R 32_data_quality_validation.R 33_analytical_population.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 30_environment_setup
# #############################################################
# =============================================================
# Script 30 - Environment setup
# Purpose: load packages, configuration, theme, helper functions,
#          create output folders and fingerprint the input files.
# =============================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(lubridate)
  library(scales)
  library(skimr)
  library(naniar)
  library(corrplot)
  library(sf)
  library(spdep)
  library(fixest)
  library(broom)
  library(sparklyr)
  library(DBI)
  library(patchwork)
  library(digest)
})

source("config/analysis_config.R")
set.seed(analysis_config$random_seed)

# ---- Output folders ------------------------------------------------
output_dirs <- c(
  "outputs/tables", "outputs/figures", "outputs/maps",
  "outputs/statistics", "outputs/spark_execution_plans",
  "outputs/logs", "outputs/reports"
)
for (folder in output_dirs) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
}

# ---- Consistent plot theme ----------------------------------------
theme_rapidrail <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold", size = 16),
      plot.subtitle    = element_text(size = 11, colour = "grey40"),
      axis.title       = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      plot.caption     = element_text(size = 9, colour = "grey40")
    )
}
theme_set(theme_rapidrail())

# Fixed colours for the seven railway lines (used in every chart)
line_colours <- c(
  "KL Monorail"      = "#7DBA3C",
  "LRT Ampang"       = "#E57200",
  "LRT Kelana Jaya"  = "#D50032",
  "LRT Shah Alam"    = "#2E8B9A",
  "LRT Sri Petaling" = "#8D1B3D",
  "MRT Kajang"       = "#007A33",
  "MRT Putrajaya"    = "#F2B300"
)

# ---- Reusable export helpers --------------------------------------
save_table <- function(data, filename, folder = "outputs/tables") {
  write.csv(data, file.path(folder, filename), row.names = FALSE)
}

save_plot <- function(plot, filename,
                      width  = analysis_config$figure_width,
                      height = analysis_config$figure_height,
                      folder = "outputs/figures") {
  ggsave(
    filename = file.path(folder, filename), plot = plot,
    width = width, height = height,
    dpi = analysis_config$figure_dpi, bg = "white"
  )
}

# Simple logger: prints and appends to a run log
log_note <- function(...) {
  msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(...))
  message(msg)
  cat(msg, "\n", file = "outputs/logs/analysis_notes.txt", append = TRUE)
}

# ---- Spark readiness check (Windows needs Hadoop winutils.exe) ----
spark_ready <- function() {
  if (.Platform$OS.type != "windows") return(TRUE)
  homes <- sparklyr::spark_installed_versions()$dir
  if (length(homes) == 0) return(FALSE)
  winutils <- file.path(homes, "tmp", "hadoop", "bin", "winutils.exe")
  any(file.exists(winutils)) ||
    (Sys.getenv("HADOOP_HOME") != "" &&
       file.exists(file.path(Sys.getenv("HADOOP_HOME"), "bin", "winutils.exe")))
}

# ---- Verify and fingerprint input files ---------------------------
input_files <- vapply(c(
  "rapidrail_integrated_station_daily_2023_2026.parquet",
  "rapidrail_integrated_feature_dictionary.csv",
  "rapidrail_integrated_predictor_groups.rds",
  "rapidrail_final_integration_audit.rds"
), input_path, character(1), USE.NAMES = FALSE)
stopifnot(all(file.exists(input_files)))

input_manifest <- data.frame(
  file       = basename(input_files),
  size_bytes = file.info(input_files)$size,
  sha256     = vapply(input_files,
                      function(x) digest(file = x, algo = "sha256"),
                      character(1)),
  row.names  = NULL
)
save_table(input_manifest, "input_file_manifest.csv")

log_note("Script 30: environment ready, ", nrow(input_manifest), " input files fingerprinted.")


# #############################################################
# PART: 31_data_understanding
# #############################################################
# =============================================================
# Script 31 - Data understanding
# Purpose: load the four handover files and document structure,
#          feature families and predictor groups.
# =============================================================

rapidrail_raw <- read_parquet(
  input_path("rapidrail_integrated_station_daily_2023_2026.parquet")
)
# rapidrail_raw is the untouched reference copy - never overwrite it.

feature_dictionary <- read.csv(
  input_path("rapidrail_integrated_feature_dictionary.csv"),
  stringsAsFactors = FALSE
)
predictor_groups  <- readRDS(input_path("rapidrail_integrated_predictor_groups.rds"))
integration_audit <- readRDS(input_path("rapidrail_final_integration_audit.rds"))

# ---- Schema summary -------------------------------------------------
schema_summary <- data.frame(
  variable      = names(rapidrail_raw),
  r_class       = vapply(rapidrail_raw, function(x) class(x)[1], character(1)),
  missing_count = colSums(is.na(rapidrail_raw)),
  row.names     = NULL
) %>%
  left_join(feature_dictionary %>%
              select(variable, data_type, feature_family),
            by = "variable")
save_table(schema_summary, "dataset_schema_summary.csv")

# ---- Dictionary structure check ------------------------------------
required_dictionary_columns <- c(
  "variable", "description", "data_type", "feature_family",
  "baseline_candidate", "disruption_aware_candidate",
  "retrospective_candidate", "availability_note"
)
stopifnot(all(required_dictionary_columns %in% names(feature_dictionary)))

# ---- Feature composition -------------------------------------------
feature_composition <- feature_dictionary %>%
  count(feature_family, sort = TRUE, name = "variables")
save_table(feature_composition, "feature_composition.csv")

feature_family_plot <- ggplot(
  feature_composition,
  aes(reorder(feature_family, variables), variables)
) +
  geom_col(fill = "#2878B5") +
  geom_text(aes(label = variables), hjust = -0.2, size = 3.5) +
  coord_flip() +
  expand_limits(y = max(feature_composition$variables) * 1.1) +
  labs(title = "Integrated Dataset: Variables by Feature Family",
       subtitle = paste(sum(feature_composition$variables), "variables in 12 families"),
       x = NULL, y = "Number of variables")
save_plot(feature_family_plot, "00_feature_family_composition.png", height = 6)

# ---- Predictor group summary (overlapping groups) ------------------
predictor_group_summary <- feature_dictionary %>%
  summarise(
    baseline         = sum(baseline_candidate),
    disruption_aware = sum(disruption_aware_candidate),
    retrospective    = sum(retrospective_candidate)
  )
save_table(predictor_group_summary, "predictor_group_summary.csv")

# ---- Member 1's audit tables saved for reference -------------------
save_table(as.data.frame(integration_audit$dataset_summary), "m1_audit_dataset_summary.csv")
save_table(as.data.frame(integration_audit$annual_summary), "m1_audit_annual_summary.csv")
save_table(as.data.frame(integration_audit$modelling_population), "m1_audit_modelling_population.csv")
save_table(as.data.frame(integration_audit$lag_validation), "m1_audit_lag_validation.csv")

log_note("Script 31: loaded ", nrow(rapidrail_raw), " rows x ", ncol(rapidrail_raw),
         " columns; audit components: ", length(integration_audit), ".")


# #############################################################
# PART: 32_data_quality_validation
# #############################################################
# =============================================================
# Script 32 - Data quality validation
# Purpose: independently verify that the handover dataset is
#          suitable for analysis (dimensions, keys, target values,
#          missingness, coordinates, regional consistency, lags).
# =============================================================

validation_results <- list()
record_check <- function(check, passed, detail = "") {
  validation_results[[length(validation_results) + 1]] <<-
    data.frame(check = check, passed = passed, detail = as.character(detail))
  if (!passed) log_note("VALIDATION FAILED: ", check, " - ", detail)
}

# ---- 9.1 Dimensions -------------------------------------------------
record_check("Row count", nrow(rapidrail_raw) == analysis_config$expected_rows, nrow(rapidrail_raw))
record_check("Column count", ncol(rapidrail_raw) == analysis_config$expected_cols, ncol(rapidrail_raw))
record_check("Station identifiers", n_distinct(rapidrail_raw$origin) == analysis_config$expected_stations,
             n_distinct(rapidrail_raw$origin))
record_check("Distinct dates", n_distinct(rapidrail_raw$date) == analysis_config$expected_dates,
             n_distinct(rapidrail_raw$date))

# ---- 9.2 Date range -------------------------------------------------
record_check("Date column is Date class", inherits(rapidrail_raw$date, "Date"))
record_check("Study start", min(rapidrail_raw$date) == analysis_config$study_start, min(rapidrail_raw$date))
record_check("Study end", max(rapidrail_raw$date) == analysis_config$study_end, max(rapidrail_raw$date))

# ---- 9.3 Primary key ------------------------------------------------
missing_keys <- rapidrail_raw %>%
  filter(is.na(date) | is.na(origin) | trimws(origin) == "")
duplicate_keys <- rapidrail_raw %>% count(date, origin) %>% filter(n > 1)
record_check("No missing keys", nrow(missing_keys) == 0, nrow(missing_keys))
record_check("No duplicate date+origin", nrow(duplicate_keys) == 0, nrow(duplicate_keys))

# ---- 9.4 Feature dictionary ----------------------------------------
undefined_variables <- setdiff(names(rapidrail_raw), feature_dictionary$variable)
unused_definitions  <- setdiff(feature_dictionary$variable, names(rapidrail_raw))
missing_descriptions <- feature_dictionary %>%
  filter(is.na(description) | trimws(description) == "")
record_check("Dictionary has unique variables", !anyDuplicated(feature_dictionary$variable))
record_check("Every column defined", length(undefined_variables) == 0, paste(undefined_variables, collapse = ";"))
record_check("Every definition used", length(unused_definitions) == 0, paste(unused_definitions, collapse = ";"))
record_check("All descriptions present", nrow(missing_descriptions) == 0, nrow(missing_descriptions))

# ---- 9.5 Target values ---------------------------------------------
ridership_quality <- rapidrail_raw %>%
  summarise(
    total_rows       = n(),
    missing_target   = sum(is.na(daily_ridership)),
    nonfinite_target = sum(!is.finite(daily_ridership) & !is.na(daily_ridership)),
    negative_target  = sum(daily_ridership < 0, na.rm = TRUE),
    zero_target      = sum(daily_ridership == 0, na.rm = TRUE),
    positive_target  = sum(daily_ridership > 0, na.rm = TRUE)
  )
save_table(ridership_quality, "ridership_target_quality.csv")
record_check("No missing/nonfinite/negative target",
             ridership_quality$missing_target == 0 &&
               ridership_quality$nonfinite_target == 0 &&
               ridership_quality$negative_target == 0)

# ---- 9.6 Missing values --------------------------------------------
missing_summary <- data.frame(
  variable      = names(rapidrail_raw),
  missing_count = colSums(is.na(rapidrail_raw)),
  missing_pct   = colMeans(is.na(rapidrail_raw)) * 100,
  row.names     = NULL
) %>%
  left_join(feature_dictionary %>% select(variable, feature_family, availability_note),
            by = "variable") %>%
  arrange(desc(missing_pct))
save_table(missing_summary, "missing_values_summary.csv")

missing_plot <- missing_summary %>%
  filter(missing_count > 0) %>%
  slice_head(n = 20) %>%
  ggplot(aes(reorder(variable, missing_pct), missing_pct)) +
  geom_col(fill = "#C76B40") +
  geom_text(aes(label = sprintf("%.1f%%", missing_pct)), hjust = -0.1, size = 3.5) +
  coord_flip() +
  expand_limits(y = 100) +
  labs(title = "Variables with Missing Values",
       subtitle = "All other variables are complete (raw integrated dataset, 221,116 rows)",
       x = NULL, y = "Missing values (%)")
save_plot(missing_plot, "01_missing_values.png", height = 5)

# ---- 9.7 Observation status ----------------------------------------
observation_status <- rapidrail_raw %>%
  count(ridership_observation_status, is_operational, eligible_for_modelling, sort = TRUE)
save_table(observation_status, "ridership_observation_status.csv")

status_metadata <- rapidrail_raw %>%
  summarise(
    preopening_zero_count     = sum(preopening_zero, na.rm = TRUE),
    preopening_positive_count = sum(preopening_positive, na.rm = TRUE),
    uncertain_initial_count   = sum(initial_coverage_uncertain, na.rm = TRUE)
  )
save_table(status_metadata, "observation_status_metadata.csv")

# ---- 9.8 Coordinates ------------------------------------------------
invalid_coordinates <- rapidrail_raw %>%
  filter((!is.na(latitude) & (latitude < -90 | latitude > 90)) |
           (!is.na(longitude) & (longitude < -180 | longitude > 180)))
station_coordinate_conflicts <- rapidrail_raw %>%
  distinct(origin, latitude, longitude) %>% count(origin) %>% filter(n > 1)
# Klang Valley bounding box (approx. 2.7-3.5 N, 101.2-102.0 E)
outside_klang_valley <- rapidrail_raw %>%
  distinct(origin, latitude, longitude) %>%
  filter(!is.na(latitude),
         latitude < 2.7 | latitude > 3.5 | longitude < 101.2 | longitude > 102.0)
record_check("Coordinates valid globally", nrow(invalid_coordinates) == 0)
record_check("One coordinate per station", nrow(station_coordinate_conflicts) == 0)
record_check("All stations inside Klang Valley box", nrow(outside_klang_valley) == 0,
             paste(outside_klang_valley$origin, collapse = ";"))

station_metadata_conflicts <- rapidrail_raw %>%
  distinct(origin, station_name, rail_line) %>% count(origin) %>% filter(n > 1)
record_check("One name/line per station", nrow(station_metadata_conflicts) == 0)

# ---- 9.9 Regional feature consistency ------------------------------
regional_variables <- grep(
  "^retro_regional_|^retro_cat_regional_|^prior1d_regional_|^prior7d_regional_|^scheduled_regional_",
  names(rapidrail_raw), value = TRUE
)
regional_violations <- rapidrail_raw %>%
  select(date, all_of(regional_variables)) %>%
  distinct() %>%
  count(date) %>%
  filter(n > 1)
record_check("Regional features constant within date", nrow(regional_violations) == 0,
             paste(length(regional_variables), "regional variables checked"))

# ---- 9.10 Historical ridership lags --------------------------------
lag_reference <- rapidrail_raw %>%
  transmute(origin, reference_date = date, reference_ridership = daily_ridership)

lag_check_summary <- bind_rows(lapply(analysis_config$lag_days, function(k) {
  lag_col <- paste0("ridership_lag_", k, "d")
  chk <- rapidrail_raw %>%
    transmute(origin, date, reference_date = date - k,
              stored_lag = .data[[lag_col]]) %>%
    left_join(lag_reference, by = c("origin", "reference_date"))
  data.frame(
    lag_variable       = lag_col,
    stored_non_missing = sum(!is.na(chk$stored_lag)),
    stored_missing     = sum(is.na(chk$stored_lag)),
    mismatches = sum(!is.na(chk$stored_lag) &
                       (is.na(chk$reference_ridership) |
                          abs(chk$stored_lag - chk$reference_ridership) > 1e-8)),
    # missing lag although the reference day exists (likely masked by eligibility rules)
    missing_but_reference_exists = sum(is.na(chk$stored_lag) & !is.na(chk$reference_ridership))
  )
}))
save_table(lag_check_summary, "lag_verification.csv")
record_check("All stored lags match reference day", all(lag_check_summary$mismatches == 0))

# ---- 9.11 Annual coverage ------------------------------------------
annual_coverage <- rapidrail_raw %>%
  group_by(year) %>%
  summarise(
    observations     = n(),
    stations         = n_distinct(origin),
    dates            = n_distinct(date),
    operational_rows = sum(is_operational, na.rm = TRUE),
    eligible_rows    = sum(eligible_for_modelling, na.rm = TRUE),
    eligible_stations = n_distinct(origin[eligible_for_modelling]),
    .groups = "drop"
  )
save_table(annual_coverage, "annual_data_coverage.csv")

annual_coverage_plot <- annual_coverage %>%
  select(year, observations, operational_rows, eligible_rows) %>%
  pivot_longer(-year, names_to = "population", values_to = "rows") %>%
  mutate(population = factor(population,
                             levels = c("observations", "operational_rows", "eligible_rows"),
                             labels = c("All rows", "Operational", "Modelling eligible"))) %>%
  ggplot(aes(factor(year), rows, fill = population)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = comma) +
  scale_fill_manual(values = c("#9BB7D4", "#2878B5", "#1B3F66")) +
  labs(title = "Annual Station-Day Coverage",
       subtitle = "2026 covers 1 January - 7 October only",
       x = "Year", y = "Station-day rows", fill = NULL)
save_plot(annual_coverage_plot, "01b_annual_coverage.png", height = 6)

# Station-date coverage heatmap (which stations are eligible on which month)
coverage_heatmap_data <- rapidrail_raw %>%
  mutate(month_date = floor_date(date, "month")) %>%
  group_by(origin, rail_line, month_date) %>%
  summarise(eligible_share = mean(eligible_for_modelling), .groups = "drop")
coverage_heatmap <- ggplot(coverage_heatmap_data,
                           aes(month_date, reorder(origin, desc(origin)), fill = eligible_share)) +
  geom_tile() +
  scale_fill_gradient(low = "grey90", high = "#1B3F66", labels = percent) +
  facet_grid(rail_line ~ ., scales = "free_y", space = "free_y") +
  labs(title = "Station-Month Eligibility Coverage",
       subtitle = "Share of days in each month that are modelling-eligible",
       x = "Month", y = NULL, fill = "Eligible days") +
  theme(axis.text.y = element_text(size = 4), strip.text.y = element_text(angle = 0, size = 7))
save_plot(coverage_heatmap, "01c_station_coverage_heatmap.png", height = 14)

# ---- Save validation results ---------------------------------------
validation_table <- bind_rows(validation_results)
save_table(validation_table, "data_validation_checks.csv")
log_note("Script 32: ", sum(validation_table$passed), "/", nrow(validation_table), " validation checks passed.")

# Hard stops: analysis must not continue on a broken key or target
stopifnot(nrow(duplicate_keys) == 0, nrow(missing_keys) == 0,
          ridership_quality$missing_target == 0)


# #############################################################
# PART: 33_analytical_population
# #############################################################
# =============================================================
# Script 33 - Analytical population construction
# Purpose: build the populations each analysis should use, instead
#          of treating all 221,116 rows as equivalent.
# =============================================================

# ---- 10.1 Operational and eligible populations --------------------
rapidrail_operational <- rapidrail_raw %>% filter(is_operational == TRUE)
rapidrail_eda         <- rapidrail_raw %>% filter(eligible_for_modelling == TRUE)

stopifnot(
  nrow(rapidrail_operational) == analysis_config$expected_operational_rows,
  nrow(rapidrail_eda) == analysis_config$expected_eligible_rows
)

# Eligibility must be nested inside operational status
eligibility_conflicts <- rapidrail_raw %>%
  filter(eligible_for_modelling == TRUE & (is.na(is_operational) | is_operational == FALSE))
stopifnot(nrow(eligibility_conflicts) == 0)

# ---- 10.2 Calendar labels -------------------------------------------
weekday_labels <- c("Monday", "Tuesday", "Wednesday", "Thursday",
                    "Friday", "Saturday", "Sunday")

calendar_check <- rapidrail_eda %>%
  filter(!is.na(day_of_week), !is.na(weekday_name),
         as.character(weekday_name) != weekday_labels[day_of_week])
stopifnot(nrow(calendar_check) == 0)

add_labels <- function(data) {
  data %>%
    mutate(
      weekday_label  = factor(day_of_week, levels = 1:7, labels = weekday_labels),
      month_date     = floor_date(date, "month"),
      year_month     = format(date, "%Y-%m"),
      day_type       = if_else(is_weekend == 1, "Weekend", "Weekday"),
      holiday_status = if_else(holiday_any_region == 1, "Public holiday", "Non-holiday")
    )
}
rapidrail_eda         <- add_labels(rapidrail_eda)
rapidrail_operational <- add_labels(rapidrail_operational)

# ---- 10.3 Comparable annual population (1 Jan - 7 Oct each year) ---
rapidrail_comparable <- rapidrail_eda %>%
  filter(month < 10 | (month == 10 & day_of_month <= 7)) %>%
  filter(!(month == 2 & day_of_month == 29))   # matched month-days only

# ---- 10.4 Balanced station-date panel -------------------------------
comparison_years <- 2023:2026
expected_days_per_year <- length(seq.Date(as.Date("2023-01-01"),
                                          as.Date("2023-10-07"), by = "day"))

balanced_station_ids <- rapidrail_comparable %>%
  group_by(origin, year) %>%
  summarise(observed_days = n_distinct(date), .groups = "drop") %>%
  group_by(origin) %>%
  summarise(
    years_covered     = n_distinct(year),
    complete_coverage = all(observed_days == expected_days_per_year),
    .groups = "drop"
  ) %>%
  filter(years_covered == length(comparison_years), complete_coverage) %>%
  pull(origin)

rapidrail_balanced <- rapidrail_comparable %>% filter(origin %in% balanced_station_ids)
log_note("Script 33: balanced panel keeps ", length(balanced_station_ids), " of ",
         n_distinct(rapidrail_comparable$origin), " stations (", expected_days_per_year,
         " matched days per year).")

# ---- 10.5 Disruption population -------------------------------------
rapidrail_disruption <- rapidrail_eda %>% filter(in_common_report_period == TRUE)

# ---- 10.8 Population summary ----------------------------------------
population_names <- c("rapidrail_raw", "rapidrail_operational", "rapidrail_eda",
                      "rapidrail_comparable", "rapidrail_balanced",
                      "rapidrail_disruption")

population_summary <- bind_rows(lapply(population_names, function(object_name) {
  x <- get(object_name)
  data.frame(
    population   = object_name,
    observations = nrow(x),
    stations     = n_distinct(x$origin),
    dates        = n_distinct(x$date),
    start        = if (nrow(x) > 0) min(x$date) else as.Date(NA),
    end          = if (nrow(x) > 0) max(x$date) else as.Date(NA),
    total_trips  = sum(x$daily_ridership, na.rm = TRUE)
  )
}))
save_table(population_summary, "analytical_population_summary.csv")

population_plot <- population_summary %>%
  mutate(population = factor(population, levels = rev(population))) %>%
  ggplot(aes(population, observations)) +
  geom_col(fill = "#2878B5") +
  geom_text(aes(label = paste0(comma(observations), "  (", stations, " stations)")),
            hjust = -0.05, size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.35))) +
  labs(title = "Analytical Populations",
       subtitle = "Each analysis uses the population that fits its question",
       x = NULL, y = "Station-day observations")
save_plot(population_plot, "01d_analytical_populations.png", height = 5)
