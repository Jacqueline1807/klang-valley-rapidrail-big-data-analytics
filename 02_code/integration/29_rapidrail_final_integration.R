# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 29_rapidrail_final_integration.R
# Purpose: Integrate the analytical dataset using Spark SQL
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(sparklyr)
library(DBI)
library(dplyr)
library(stringr)
library(purrr)
library(arrow)


# 1. Validate Spark connection ------------------------------

stopifnot(exists("sc"), spark_connection_is_open(sc))

spark_test <- dbGetQuery(sc, "SELECT 1 + 1 AS test")
stopifnot(spark_test$test == 2)

dbExecute(sc, "SET spark.sql.session.timeZone=Asia/Kuala_Lumpur")
dbExecute(sc, "SET spark.sql.parquet.enableVectorizedReader=false")


# 2. Load analytical datasets -------------------------------

daily_origin <- read_parquet(
  "01_data/processed/rapidrail_daily_origin_2023_2026.parquet"
) %>%
  mutate(date = as.Date(date))

ridership_station_day_eligibility <- readRDS(
  "01_data/intermediate/ridership_station_day_eligibility.rds"
)

rail_station_crosswalk_refined <- readRDS(
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

rail_network_reference <- readRDS(
  "01_data/reference/gtfs_rail_network_reference.rds"
)

holidays_daily <- read.csv(
  "01_data/processed/public_holidays_cleaned_2023_2026.csv"
) %>%
  as_tibble() %>%
  mutate(date = as.Date(date))

daily_station_disruption_features_final <- readRDS(
  "01_data/processed/disruption_daily_station_features_final.rds"
)

daily_regional_disruption_features_final <- readRDS(
  "01_data/processed/disruption_daily_regional_features_final.rds"
)

daily_station_forecast_features <- readRDS(
  "01_data/processed/disruption_daily_station_forecast_features.rds"
)

daily_regional_forecast_features <- readRDS(
  "01_data/processed/disruption_daily_regional_forecast_features.rds"
)

temporal_report_coverage_reference <- readRDS(
  "01_data/reference/disruption_temporal_report_coverage.rds"
)

eligible_disruption_post_days <- readRDS(
  "01_data/intermediate/disruption_eligible_post_days.rds"
)

publication_reference_primary <- readRDS(
  "01_data/intermediate/disruption_primary_publication_reference.rds"
)


# 3. Validate analytical inputs -----------------------------

# Unique analytical keys prevent joins from duplicating
# station-day observations and ridership values.

integration_inputs <- list(
  original_ridership = daily_origin,
  operational_ridership = ridership_station_day_eligibility,
  station_reference = rail_station_crosswalk_refined,
  network_reference = rail_network_reference,
  holidays = holidays_daily,
  retrospective_station = daily_station_disruption_features_final,
  retrospective_regional = daily_regional_disruption_features_final,
  forecast_station = daily_station_forecast_features,
  forecast_regional = daily_regional_forecast_features,
  coverage = temporal_report_coverage_reference
)

input_keys <- list(
  original_ridership = c("date", "origin"),
  operational_ridership = c("date", "origin"),
  station_reference = "origin",
  network_reference = c("origin", "gtfs_route_id", "gtfs_stop_id"),
  holidays = "date",
  retrospective_station = c("date", "origin"),
  retrospective_regional = "date",
  forecast_station = c("date", "origin"),
  forecast_regional = "date",
  coverage = "date"
)

integration_input_summary <- imap_dfr(
  integration_inputs,
  ~ tibble(dataset = .y, rows = nrow(.x), columns = ncol(.x))
)

join_key_audit <- imap_dfr(
  integration_inputs,
  function(data, name) {
    keys <- input_keys[[name]]
    stopifnot(all(keys %in% names(data)))
    
    tibble(
      dataset = name,
      join_keys = paste(keys, collapse = " + "),
      missing_keys = sum(!complete.cases(data[keys])),
      duplicated_keys = sum(duplicated(data[keys]))
    )
  }
) %>%
  mutate(valid = missing_keys == 0 & duplicated_keys == 0)

print(integration_input_summary)
print(join_key_audit)

stopifnot(all(join_key_audit$valid))

original_row_count <- nrow(daily_origin)

# Compare values while allowing integer storage differences
# introduced by Spark and Parquet.

same_values <- function(x, y) {
  if (inherits(x, "integer64")) x <- as.numeric(x)
  if (inherits(y, "integer64")) y <- as.numeric(y)
  
  length(x) == length(y) &&
    identical(is.na(x), is.na(y)) &&
    all(x[!is.na(x)] == y[!is.na(y)])
}

original_ridership_check <- daily_origin %>%
  select(date, origin, daily_ridership) %>%
  arrange(date, origin)

operational_ridership_check <- ridership_station_day_eligibility %>%
  select(date, origin, daily_ridership) %>%
  arrange(date, origin)

stopifnot(
  original_row_count > 0,
  nrow(publication_reference_primary) > 0,
  nrow(eligible_disruption_post_days) > 0,
  all(map_lgl(
    names(original_ridership_check),
    ~ same_values(
      original_ridership_check[[.x]],
      operational_ridership_check[[.x]]
    )
  ))
)


# 4. Establish study and comparison periods -----------------

# Both forecasting models must be compared using the same
# temporal coverage and eligible station-day observations.

study_start <- min(daily_origin$date)
study_end <- max(daily_origin$date)

first_primary_publication <- min(
  publication_reference_primary$verified_publication_date
)

last_primary_publication <- max(
  publication_reference_primary$verified_publication_date
)

first_collected_event <- min(eligible_disruption_post_days$event_date)
last_collected_event <- max(eligible_disruption_post_days$event_date)

comparison_start <- max(
  study_start, first_primary_publication, first_collected_event
)

comparison_end <- min(
  study_end, last_primary_publication, last_collected_event
)

stopifnot(comparison_start <= comparison_end)

study_coverage_summary <- tibble(
  ridership_start = study_start,
  ridership_end = study_end,
  primary_publication_start = first_primary_publication,
  primary_publication_end = last_primary_publication,
  event_report_start = first_collected_event,
  event_report_end = last_collected_event,
  common_comparison_start = comparison_start,
  common_comparison_end = comparison_end,
  days_after_common_period = as.integer(study_end - comparison_end)
)


# 5. Prepare station reference -----------------------------

# Summarise shared line memberships without duplicating
# the original ridership station identifiers.

rail_line_membership_summary <- rail_network_reference %>%
  group_by(station_code, origin) %>%
  summarise(
    current_line_memberships = paste(
      sort(unique(gtfs_route_id)), collapse = "; "
    ),
    current_line_membership_count = n_distinct(gtfs_route_id),
    .groups = "drop"
  )

rail_spatial_reference <- rail_station_crosswalk_refined %>%
  select(
    origin, station_code, station_name,
    gtfs_stop_id, gtfs_route_id,
    latitude = rail_lat,
    longitude = rail_lon
  ) %>%
  left_join(
    rail_line_membership_summary,
    by = c("station_code", "origin"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    rail_line = case_when(
      str_starts(station_code, "AG") ~ "LRT Ampang",
      str_starts(station_code, "SP") ~ "LRT Sri Petaling",
      str_starts(station_code, "KJ") ~ "LRT Kelana Jaya",
      str_starts(station_code, "KG") ~ "MRT Kajang",
      str_starts(station_code, "PY") ~ "MRT Putrajaya",
      str_starts(station_code, "MR") ~ "KL Monorail",
      str_starts(station_code, "SA") ~ "LRT Shah Alam",
      TRUE ~ "Unclassified"
    )
  )

stopifnot(
  all(is.finite(rail_spatial_reference$latitude)),
  all(is.finite(rail_spatial_reference$longitude)),
  all(abs(rail_spatial_reference$latitude) <= 90),
  all(abs(rail_spatial_reference$longitude) <= 180),
  !anyNA(rail_spatial_reference$current_line_memberships),
  all(rail_spatial_reference$rail_line != "Unclassified")
)


# 6. Prepare calendar and holiday features ------------------

# Calculate calendar features once per date instead of
# repeating calculations for every station-day.

holiday_flag_columns <- c(
  "holiday_kl", "holiday_putrajaya",
  "holiday_selangor", "is_replacement"
)

if (!"holiday_name" %in% names(holidays_daily) &&
    "holiday" %in% names(holidays_daily)) {
  holidays_daily <- holidays_daily %>%
    rename(holiday_name = holiday)
}

stopifnot(
  all(c("date", "holiday_name", holiday_flag_columns) %in%
        names(holidays_daily)),
  !anyNA(holidays_daily[holiday_flag_columns]),
  all(map_lgl(
    holidays_daily[holiday_flag_columns],
    ~ all(.x %in% c(0, 1))
  ))
)

coverage_metadata_reference <- temporal_report_coverage_reference %>%
  select(
    date,
    collected_publication_present,
    primary_publication_present,
    collected_event_report_present,
    after_last_collected_publication,
    after_last_collected_event
  )

calendar_reference <- tibble(
  date = seq.Date(study_start, study_end, by = "day")
) %>%
  left_join(
    holidays_daily %>%
      select(date, holiday_name, all_of(holiday_flag_columns)),
    by = "date",
    relationship = "one-to-one"
  ) %>%
  left_join(
    coverage_metadata_reference,
    by = "date",
    relationship = "one-to-one"
  ) %>%
  mutate(
    across(all_of(holiday_flag_columns), ~ coalesce(as.integer(.x), 0L)),
    holiday_name = coalesce(holiday_name, "No listed public holiday"),
    
    holiday_any_region = as.integer(
      holiday_kl == 1 | holiday_putrajaya == 1 | holiday_selangor == 1
    ),
    
    holiday_all_regions = as.integer(
      holiday_kl == 1 & holiday_putrajaya == 1 & holiday_selangor == 1
    ),
    
    year = as.integer(format(date, "%Y")),
    month = as.integer(format(date, "%m")),
    day_of_month = as.integer(format(date, "%d")),
    day_of_week = as.integer(format(date, "%u")),
    day_of_year = as.integer(format(date, "%j")),
    iso_week = as.integer(format(date, "%V")),
    quarter = ((month - 1L) %/% 3L) + 1L,
    
    weekday_name = c(
      "Monday", "Tuesday", "Wednesday", "Thursday",
      "Friday", "Saturday", "Sunday"
    )[day_of_week],
    
    is_weekend = as.integer(day_of_week %in% c(6L, 7L)),
    is_weekday = 1L - is_weekend,
    
    is_leap_year = year %% 400L == 0L |
      (year %% 4L == 0L & year %% 100L != 0L),
    
    days_in_year = if_else(is_leap_year, 366L, 365L),
    study_day_index = as.integer(date - study_start),
    
    # Cyclical encoding captures recurring seasonal patterns.
    weekday_sin = sin(2 * pi * (day_of_week - 1) / 7),
    weekday_cos = cos(2 * pi * (day_of_week - 1) / 7),
    month_sin = sin(2 * pi * (month - 1) / 12),
    month_cos = cos(2 * pi * (month - 1) / 12),
    annual_sin = sin(2 * pi * (day_of_year - 1) / days_in_year),
    annual_cos = cos(2 * pi * (day_of_year - 1) / days_in_year),
    
    holiday_on_weekend = as.integer(
      holiday_any_region == 1 & is_weekend == 1
    ),
    
    in_common_report_period =
      date >= comparison_start & date <= comparison_end,
    
    prior7d_window_within_report_period =
      date - 7L >= first_primary_publication &
      date - 1L <= last_primary_publication
  )

stopifnot(
  !anyNA(calendar_reference),
  anyDuplicated(calendar_reference$date) == 0,
  all(calendar_reference$day_of_week %in% 1:7),
  all(calendar_reference$is_weekday + calendar_reference$is_weekend == 1)
)


# 7. Separate retrospective and forecasting features --------

# Prefix retrospective features to distinguish event-day
# information from publication-aware forecasting predictors.

retrospective_station_reference <-
  daily_station_disruption_features_final %>%
  rename_with(~ paste0("retro_", .x), -c(date, origin))

retrospective_regional_reference <-
  daily_regional_disruption_features_final %>%
  rename_with(~ paste0("retro_", .x), -date)

retrospective_station_columns <- setdiff(
  names(retrospective_station_reference), c("date", "origin")
)

retrospective_regional_columns <- setdiff(
  names(retrospective_regional_reference), "date"
)

retrospective_feature_columns <- c(
  retrospective_station_columns, retrospective_regional_columns
)

station_forecast_columns <- setdiff(
  names(daily_station_forecast_features), c("date", "origin")
)

regional_forecast_columns <- setdiff(
  names(daily_regional_forecast_features), "date"
)

forecast_disruption_columns <- c(
  station_forecast_columns, regional_forecast_columns
)

all_disruption_columns <- c(
  retrospective_feature_columns, forecast_disruption_columns
)

stopifnot(
  anyDuplicated(all_disruption_columns) == 0,
  all(str_detect(
    forecast_disruption_columns, "^(prior1d_|prior7d_|scheduled_)"
  ))
)


# 8. Register analytical tables in Spark --------------------

# Use local Parquet staging and direct Spark SQL registration.
# This avoids the Parquet registration issues encountered
# during the original ridership ingestion.

staging_root <- file.path(
  Sys.getenv("LOCALAPPDATA"), "BDA", "integration"
)

dir.create(staging_root, recursive = TRUE, showWarnings = FALSE)

staging_dir <- tempfile("integration_", tmpdir = staging_root)
dir.create(staging_dir)

staging_dir <- normalizePath(
  staging_dir, winslash = "/", mustWork = TRUE
)

spark_inputs <- list(
  bda29_base = ridership_station_day_eligibility,
  bda29_station = rail_spatial_reference,
  bda29_calendar = calendar_reference,
  bda29_retro_station = retrospective_station_reference,
  bda29_retro_regional = retrospective_regional_reference,
  bda29_forecast_station = daily_station_forecast_features,
  bda29_forecast_regional = daily_regional_forecast_features
)

for (table_name in names(spark_inputs)) {
  staging_file <- file.path(staging_dir, paste0(table_name, ".parquet"))
  
  write_parquet(
    spark_inputs[[table_name]],
    staging_file,
    version = "1.0",
    compression = "snappy"
  )
  
  staging_uri <- paste0(
    "file:///",
    normalizePath(staging_file, winslash = "/", mustWork = TRUE)
  )
  
  dbExecute(sc, sprintf(
    "CREATE OR REPLACE TEMP VIEW `%s` AS
     SELECT * FROM parquet.`%s`",
    table_name, staging_uri
  ))
  
  message("Registered Spark table: ", table_name)
}


# 9. Construct Spark SQL integration -----------------------

# Use left joins to preserve every original station-day.
# Missing report counts become zero, while unavailable
# historical ridership values remain NULL.

sql_columns <- function(alias, columns, fill_zero = FALSE) {
  qualified <- paste0(alias, ".`", columns, "`")
  
  if (fill_zero) {
    qualified <- paste0(
      "COALESCE(", qualified, ", 0) AS `", columns, "`"
    )
  }
  
  qualified
}

station_columns <- setdiff(
  names(rail_spatial_reference), c("origin", "station_code")
)

calendar_columns <- setdiff(names(calendar_reference), "date")

ridership_lag_days <- c(1L, 7L, 14L, 28L)
ridership_lag_columns <- paste0("ridership_lag_", ridership_lag_days, "d")

# Ensure that the selected tables do not introduce duplicate
# column names into the integrated dataset.

stopifnot(
  anyDuplicated(c(
    names(ridership_station_day_eligibility),
    station_columns,
    calendar_columns,
    all_disruption_columns,
    ridership_lag_columns,
    "eligible_for_paired_model_comparison"
  )) == 0
)

select_columns <- c(
  "b.*",
  sql_columns("s", station_columns),
  sql_columns("c", calendar_columns),
  sql_columns("rs", retrospective_station_columns, TRUE),
  sql_columns("rr", retrospective_regional_columns, TRUE),
  sql_columns("fs", station_forecast_columns, TRUE),
  sql_columns("fr", regional_forecast_columns, TRUE),
  
  "(b.eligible_for_modelling
    AND c.in_common_report_period
    AND c.prior7d_window_within_report_period)
    AS eligible_for_paired_model_comparison",
  
  paste0(
    "l", ridership_lag_days,
    ".daily_ridership AS ", ridership_lag_columns
  )
)

# Match historical ridership using exact calendar dates.
# Unlike row-based lag(), this does not shift across gaps.

lag_joins <- paste0(
  "LEFT JOIN lag_source l", ridership_lag_days,
  " ON b.origin = l", ridership_lag_days, ".origin",
  " AND DATE_SUB(b.date, ", ridership_lag_days, ")",
  " = l", ridership_lag_days, ".date"
)

integration_sql <- paste(
  "
  WITH lag_source AS (
    SELECT date, origin, daily_ridership
    FROM bda29_base
    WHERE eligible_for_modelling = TRUE
  )

  SELECT
  ",
  
  paste(select_columns, collapse = ",\n"),
  
  "
  FROM bda29_base b

  LEFT JOIN bda29_station s
    ON b.origin = s.origin
    AND b.station_code = s.station_code

  LEFT JOIN bda29_calendar c
    ON b.date = c.date

  LEFT JOIN bda29_retro_station rs
    ON b.date = rs.date AND b.origin = rs.origin

  LEFT JOIN bda29_retro_regional rr
    ON b.date = rr.date

  LEFT JOIN bda29_forecast_station fs
    ON b.date = fs.date AND b.origin = fs.origin

  LEFT JOIN bda29_forecast_regional fr
    ON b.date = fr.date
  ",
  
  paste(lag_joins, collapse = "\n")
)


# 10. Execute Spark integration ----------------------------

# Save the SQL query and physical execution plan for
# reproducibility and documentation of Spark processing.

spark_execution_plan <- dbGetQuery(
  sc, paste("EXPLAIN FORMATTED", integration_sql)
)

writeLines(
  as.character(unlist(spark_execution_plan)),
  "03_outputs/logs/rapidrail_final_integration_plan.txt"
)

writeLines(
  integration_sql,
  "03_outputs/logs/rapidrail_final_integration.sql"
)

dbExecute(sc, paste(
  "CREATE OR REPLACE TEMP VIEW bda29_integrated AS",
  integration_sql
))

# Retrieve integrated Spark results in quarterly batches
# to limit memory usage and avoid Hadoop's Windows
# native filesystem writing incompatibility.

message("Collecting integrated Spark SQL results...")

integrated_schema <- dbGetQuery(
  sc, "DESCRIBE bda29_integrated"
)

date_columns <- integrated_schema$col_name[
  integrated_schema$data_type == "date"
]

# Cast Spark dates to strings during transfer to avoid
# date conversion issues between Spark and R.

collect_columns <- paste0(
  "`", integrated_schema$col_name, "`"
)

collect_columns[
  integrated_schema$data_type == "date"
] <- paste0(
  "CAST(`", date_columns, "` AS STRING) AS `",
  date_columns, "`"
)

batch_starts <- seq.Date(
  study_start, study_end, by = "3 months"
)

batch_ends <- c(batch_starts[-1], study_end + 1L)

integrated_batches <- lapply(
  seq_along(batch_starts),
  function(i) {
    
    message(
      "Collecting: ", batch_starts[i],
      " to ", batch_ends[i] - 1L
    )
    
    batch_query <- sprintf(
      paste(
        "SELECT %s FROM bda29_integrated",
        "WHERE date >= DATE '%s'",
        "AND date < DATE '%s'"
      ),
      paste(collect_columns, collapse = ", "),
      format(batch_starts[i], "%Y-%m-%d"),
      format(batch_ends[i], "%Y-%m-%d")
    )
    
    dbGetQuery(sc, batch_query)
  }
)

rapidrail_integrated_master <- bind_rows(integrated_batches) %>%
  as_tibble() %>%
  mutate(across(all_of(date_columns), as.Date)) %>%
  arrange(date, origin) %>%
  relocate(
    date, origin, daily_ridership,
    station_code, station_name, rail_line,
    latitude, longitude,
    is_operational, eligible_for_modelling,
    eligible_for_paired_model_comparison
  )

rm(integrated_batches)
gc()

stopifnot(
  nrow(rapidrail_integrated_master) == original_row_count
)

message(
  "Spark integration collected successfully: ",
  nrow(rapidrail_integrated_master), " records."
)


# 11. Validate integrated source features -------------------

# Independently compare Spark output against the original
# source feature values using their analytical keys.

validate_feature_merge <- function(data, keys, columns, fill_zero = FALSE) {
  lookup <- data %>%
    select(all_of(keys)) %>%
    mutate(source_row = row_number())
  
  index <- rapidrail_integrated_master %>%
    select(all_of(keys)) %>%
    left_join(lookup, by = keys, relationship = "many-to-one") %>%
    pull(source_row)
  
  all(map_lgl(columns, function(column) {
    expected <- data[[column]][index]
    
    if (fill_zero) expected <- coalesce(expected, 0L)
    
    same_values(rapidrail_integrated_master[[column]], expected)
  }))
}

feature_merge_audit <- tibble(
  dataset = c(
    "Station reference",
    "Calendar and holidays",
    "Retrospective station",
    "Retrospective regional",
    "Forecast station",
    "Forecast regional"
  ),
  
  valid = c(
    validate_feature_merge(
      rail_spatial_reference,
      c("origin", "station_code"), station_columns
    ),
    
    validate_feature_merge(
      calendar_reference, "date", calendar_columns
    ),
    
    validate_feature_merge(
      retrospective_station_reference,
      c("date", "origin"), retrospective_station_columns, TRUE
    ),
    
    validate_feature_merge(
      retrospective_regional_reference,
      "date", retrospective_regional_columns, TRUE
    ),
    
    validate_feature_merge(
      daily_station_forecast_features,
      c("date", "origin"), station_forecast_columns, TRUE
    ),
    
    validate_feature_merge(
      daily_regional_forecast_features,
      "date", regional_forecast_columns, TRUE
    )
  )
)

print(feature_merge_audit)
stopifnot(all(feature_merge_audit$valid))

# Confirm that every disruption feature source key appears
# in the integrated station-day dataset.

for (source_name in c(
  "bda29_retro_station", "bda29_retro_regional",
  "bda29_forecast_station", "bda29_forecast_regional"
)) {
  source_data <- spark_inputs[[source_name]]
  keys <- intersect(c("date", "origin"), names(source_data))
  
  unmatched_keys <- anti_join(
    source_data %>% select(all_of(keys)),
    rapidrail_integrated_master %>% select(all_of(keys)) %>% distinct(),
    by = keys
  )
  
  stopifnot(nrow(unmatched_keys) == 0)
}


# 12. Validate historical ridership lags --------------------

# Recalculate expected lag values in R to verify the
# exact-calendar Spark SQL joins.

ridership_lag_source <- ridership_station_day_eligibility %>%
  filter(eligible_for_modelling) %>%
  select(date, origin, daily_ridership)

lag_validation_audit <- map_dfr(
  ridership_lag_days,
  function(lag_days) {
    column <- paste0("ridership_lag_", lag_days, "d")
    
    expected <- rapidrail_integrated_master %>%
      select(date, origin) %>%
      mutate(source_date = date - lag_days) %>%
      left_join(
        ridership_lag_source %>%
          rename(
            source_date = date,
            expected_ridership = daily_ridership
          ),
        by = c("source_date", "origin"),
        relationship = "many-to-one"
      ) %>%
      pull(expected_ridership)
    
    actual <- rapidrail_integrated_master[[column]]
    valid <- same_values(actual, expected)
    
    tibble(
      feature = column,
      lag_days = lag_days,
      nonmissing_values = sum(!is.na(actual)),
      missing_values = sum(is.na(actual)),
      missing_in_eligible_rows = sum(
        is.na(actual) & rapidrail_integrated_master$eligible_for_modelling
      ),
      exact_calendar_validation = valid
    )
  }
)

print(lag_validation_audit)
stopifnot(all(lag_validation_audit$exact_calendar_validation))


# 13. Define predictor groups ------------------------------

calendar_feature_columns <- c(
  "year", "month", "day_of_month", "day_of_week",
  "day_of_year", "iso_week", "quarter",
  "is_weekend", "is_weekday", "study_day_index",
  "weekday_sin", "weekday_cos",
  "month_sin", "month_cos", "annual_sin", "annual_cos"
)

holiday_feature_columns <- c(
  holiday_flag_columns,
  "holiday_any_region",
  "holiday_all_regions",
  "holiday_on_weekend"
)

station_identifier_features <- c(
  "origin", "station_code", "rail_line"
)

spatial_feature_columns <- c("latitude", "longitude")

# Both forecasting models share the same baseline features.
# Only the disruption-aware model receives disruption features.

baseline_predictor_candidates <- c(
  station_identifier_features,
  spatial_feature_columns,
  calendar_feature_columns,
  holiday_feature_columns,
  ridership_lag_columns
)

disruption_aware_predictor_candidates <- c(
  baseline_predictor_candidates,
  forecast_disruption_columns
)

retrospective_predictor_candidates <- c(
  baseline_predictor_candidates,
  retrospective_feature_columns
)

all_predictor_candidates <- unique(c(
  disruption_aware_predictor_candidates,
  retrospective_predictor_candidates
))

stopifnot(
  all(all_predictor_candidates %in% names(rapidrail_integrated_master)),
  !"daily_ridership" %in% all_predictor_candidates,
  !any(startsWith(disruption_aware_predictor_candidates, "retro_")),
  setequal(
    setdiff(
      disruption_aware_predictor_candidates,
      baseline_predictor_candidates
    ),
    forecast_disruption_columns
  )
)


# 14. Construct feature dictionary -------------------------

# Document feature types, analytical purpose and availability
# to prevent descriptive metadata from entering forecasting models.

feature_dictionary <- tibble(
  variable = names(rapidrail_integrated_master),
  data_type = map_chr(
    rapidrail_integrated_master,
    ~ paste(class(.x), collapse = "; ")
  )
) %>%
  mutate(
    feature_family = case_when(
      variable == "daily_ridership" ~ "Prediction target",
      variable == "date" ~ "Temporal key",
      variable %in% station_identifier_features ~ "Station identifier",
      variable %in% spatial_feature_columns ~ "Spatial reference",
      variable %in% calendar_feature_columns ~ "Calendar feature",
      variable %in% holiday_feature_columns ~ "Public holiday feature",
      variable %in% ridership_lag_columns ~ "Historical ridership",
      variable %in% retrospective_station_columns ~ "Retrospective station report",
      variable %in% retrospective_regional_columns ~ "Retrospective regional report",
      variable %in% station_forecast_columns ~ "Publication-aware station report",
      variable %in% regional_forecast_columns ~ "Publication-aware regional report",
      TRUE ~ "Descriptive or quality metadata"
    ),
    
    baseline_candidate = variable %in% baseline_predictor_candidates,
    disruption_aware_candidate = variable %in% disruption_aware_predictor_candidates,
    retrospective_candidate = variable %in% retrospective_predictor_candidates,
    
    availability_note = case_when(
      variable == "daily_ridership" ~ "Prediction target only",
      
      variable %in% retrospective_feature_columns ~
        "Event-day information; retrospective analysis only",
      
      variable %in% station_forecast_columns ~
        "Earlier publication date; historical network availability unverified",
      
      variable %in% regional_forecast_columns ~
        "Earlier publication date; historical text availability not fully verified",
      
      variable %in% ridership_lag_columns ~
        "Earlier calendar-date ridership; actual release latency unverified",
      
      variable %in% spatial_feature_columns ~
        "Current GTFS coordinate reference",
      
      variable %in% holiday_feature_columns ~
        "Calendar-based; advance announcement timing not audited",
      
      variable %in% calendar_feature_columns ~
        "Deterministic calendar information",
      
      variable %in% station_identifier_features ~
        "Station reference information",
      
      TRUE ~ "Metadata; not automatically included in prediction"
    )
  )


# 14.1 Define individual feature descriptions ----------------

# Explain what every variable measures in plain English.
# These descriptions are documentation only and do not
# change any values in the analytical dataset.

variable_descriptions <- c(
  
  # Temporal key and prediction target
  date =
    "Calendar date of the station-day observation.",
  
  daily_ridership =
    "Total recorded trips originating from this station on this date. This is the prediction target.",
  
  # Station identifiers
  origin =
    "Original railway station identifier from the ridership dataset.",
  
  station_code =
    "Unique ridership station code.",
  
  station_name =
    "Human-readable railway station name.",
  
  station_prefix =
    "Prefix of the station code identifying its railway line.",
  
  rail_line =
    "Primary railway line assigned from the station code.",
  
  # Spatial and network reference
  latitude =
    "North-south geographical coordinate of the railway station in decimal degrees, using the current GTFS reference.",
  
  longitude =
    "East-west geographical coordinate of the railway station in decimal degrees, using the current GTFS reference.",
  
  gtfs_stop_id =
    "Station identifier in the current GTFS reference.",
  
  gtfs_route_id =
    "Railway route identifier in the current GTFS reference.",
  
  current_line_memberships =
    "List of railway route identifiers associated with the station in the current network reference.",
  
  current_line_membership_count =
    "Number of distinct railway route identifiers associated with the station in the current network reference.",
  
  # Operational eligibility
  operational_group =
    "Station opening or development group used to determine operational eligibility.",
  
  public_opening_date =
    "Documented public opening date of the railway station or its opening group, where available.",
  
  operational_start_in_study =
    "First date the station is considered operational within the study period.",
  
  first_positive_date =
    "Earliest date with recorded positive ridership at this station.",
  
  is_operational =
    "Whether the railway station is considered operational on the observation date.",
  
  preopening_zero =
    "Whether zero ridership was recorded before the station officially opened.",
  
  preopening_positive =
    "Whether positive ridership was recorded before the station officially opened.",
  
  initial_coverage_uncertain =
    "Whether the observation falls within an initial reporting period classified as uncertain.",
  
  ridership_observation_status =
    "Classification of the operational and data quality status of the station-day observation.",
  
  eligible_for_modelling =
    "Whether the station-day observation satisfies the operational modelling eligibility requirements.",
  
  # Calendar information
  year =
    "Calendar year of the observation.",
  
  month =
    "Calendar month, from January (1) to December (12).",
  
  day_of_month =
    "Day number within the calendar month.",
  
  day_of_week =
    "Weekday number, from Monday (1) to Sunday (7).",
  
  day_of_year =
    "Day number within the calendar year, from 1 to 365 or 366.",
  
  iso_week =
    "ISO calendar week number of the observation.",
  
  quarter =
    "Three-month period of the year: January-March (1), April-June (2), July-September (3), or October-December (4).",
  
  weekday_name =
    "Name of the weekday, such as Monday or Tuesday.",
  
  is_weekend =
    "1 if the date is Saturday or Sunday; 0 otherwise.",
  
  is_weekday =
    "1 if the date is Monday to Friday; 0 otherwise.",
  
  is_leap_year =
    "Whether the calendar year contains 366 days.",
  
  days_in_year =
    "Number of calendar days in the year, either 365 or 366.",
  
  study_day_index =
    "Number of days elapsed since the beginning of the study period, starting at 0.",
  
  # Cyclical calendar features
  weekday_sin =
    "Sine representation of the repeating seven-day weekly cycle. Used with weekday_cos to preserve the relationship between Sunday and Monday.",
  
  weekday_cos =
    "Cosine representation of the repeating seven-day weekly cycle. Used with weekday_sin to represent recurring weekly patterns.",
  
  month_sin =
    "Sine representation of the repeating twelve-month cycle. Used with month_cos to preserve the relationship between December and January.",
  
  month_cos =
    "Cosine representation of the repeating twelve-month cycle. Used with month_sin to represent recurring monthly patterns.",
  
  annual_sin =
    "Sine representation of the position of a date within the annual cycle, accounting for the actual number of days in the year.",
  
  annual_cos =
    "Cosine representation of the position of a date within the annual cycle. Used with annual_sin to represent recurring annual patterns.",
  
  # Public holiday information
  holiday_name =
    "Name of the listed public holiday on this date, or No listed public holiday when none is recorded.",
  
  holiday_kl =
    "1 if the date is a listed public holiday in Kuala Lumpur; 0 otherwise.",
  
  holiday_putrajaya =
    "1 if the date is a listed public holiday in Putrajaya; 0 otherwise.",
  
  holiday_selangor =
    "1 if the date is a listed public holiday in Selangor; 0 otherwise.",
  
  is_replacement =
    "1 if the date is a listed replacement public holiday; 0 otherwise.",
  
  holiday_any_region =
    "1 if at least one of Kuala Lumpur, Putrajaya or Selangor has a listed public holiday; 0 otherwise.",
  
  holiday_all_regions =
    "1 if all three study regions have a listed public holiday; 0 otherwise.",
  
  holiday_on_weekend =
    "1 if a listed public holiday in any study region occurs on Saturday or Sunday; 0 otherwise.",
  
  # Historical ridership
  ridership_lag_1d =
    "Recorded ridership at the same station exactly one calendar day earlier. Missing if the earlier eligible observation is unavailable.",
  
  ridership_lag_7d =
    "Recorded ridership at the same station exactly seven calendar days earlier, not the total over seven days. Missing if the earlier eligible observation is unavailable.",
  
  ridership_lag_14d =
    "Recorded ridership at the same station exactly fourteen calendar days earlier, not the total over fourteen days. Missing if the earlier eligible observation is unavailable.",
  
  ridership_lag_28d =
    "Recorded ridership at the same station exactly twenty-eight calendar days earlier, not the total over twenty-eight days. Missing if the earlier eligible observation is unavailable.",
  
  # Report coverage and comparison eligibility
  collected_publication_present =
    "Whether an eligible collected announcement was published on this date.",
  
  primary_publication_present =
    "Whether a qualifying primary announcement was published on this date.",
  
  collected_event_report_present =
    "Whether an eligible collected announcement refers to a disruption event on this date.",
  
  after_last_collected_publication =
    "Whether the date occurs after the last collected announcement publication date.",
  
  after_last_collected_event =
    "Whether the date occurs after the last collected disruption event date.",
  
  in_common_report_period =
    "Whether the date falls within the common ridership, primary publication and disruption event date range. This does not imply complete announcement coverage.",
  
  prior7d_window_within_report_period =
    "Whether all seven preceding calendar dates fall within the primary publication date range. This does not imply that announcements were collected for every preceding date.",
  
  eligible_for_paired_model_comparison =
    "Whether the observation is modelling eligible, falls within the common comparison period and has its preceding seven-day window within the primary publication date range.",
  
  retro_regional_unlocalized_report_count =
    "Number of distinct eligible regional event-day reports without resolved eligible station-level geographical exposure."
)


# 14.2 Define disruption category descriptions ---------------

# Categories describe information extracted from reports.
# They are not independently confirmed disruption causes.

category_descriptions <- c(
  accident = "accident-related incidents",
  diversion = "route diversions",
  maintenance = "maintenance activities",
  reduced_speed = "reduced-speed operations",
  road_closure = "road closures",
  service_delay = "service delays",
  service_restoration = "service restoration",
  service_suspension = "service suspension",
  station_access = "station access issues",
  technical = "technical issues",
  traffic = "traffic-related issues",
  train_withdrawal = "train withdrawal",
  unclassified = "no recognized disruption category",
  weather = "weather-related issues"
)


# 14.3 Define announcement group descriptions ----------------

# The recovery and recovery_or_mixed names refer to the
# same report group but appear in different feature names.

group_descriptions <- c(
  total = "qualifying",
  primary_other = "primary other",
  primary_other_report = "primary other",
  planned = "planned disruption",
  recovery = "recovery or mixed-phase",
  recovery_or_mixed = "recovery or mixed-phase",
  secondary = "secondary evidence"
)


# 14.4 Define geographical exposure descriptions -------------

# Exposure describes how a report is associated with a
# railway station, not whether the station was definitely
# affected by the reported disruption.

exposure_descriptions <- c(
  rail_local_issue_candidate =
    "through evidence of a possible localized railway issue",
  
  rail_station_mention =
    "through a railway station mention",
  
  rail_line_report =
    "through railway line evidence",
  
  bus_stop_text_reference =
    "through a railway station reference in bus stop text",
  
  bus_stop_proximity =
    "through an affected bus stop within the 400-metre geographical threshold",
  
  bus_route_proximity =
    "through a reported bus route with stops within the 400-metre geographical threshold",
  
  bus_route_historical =
    "through documented historical bus route connectivity"
)

scope_descriptions <- c(
  rail_local =
    "associated with this station through localized railway issue evidence",
  
  rail_station_mention =
    "associated with this station through railway station mention evidence",
  
  rail_line =
    "associated with this station through railway line evidence",
  
  bus_stop =
    "associated with this station through bus stop evidence",
  
  bus_route =
    "associated with this station through bus route connectivity evidence",
  
  regional =
    "across the study region"
)


# 14.5 Construct descriptions for retrospective features -----

# Generate descriptions using the feature naming conventions
# established during retrospective feature engineering.

describe_variable <- function(variable) {
  
  # Individually documented variables.
  if (variable %in% names(variable_descriptions)) {
    return(unname(variable_descriptions[variable]))
  }
  
  # Retrospective category counts.
  match <- str_match(
    variable,
    "^retro_cat_(rail_local|rail_station_mention|rail_line|bus_stop|bus_route|regional)_(.+)_report_count$"
  )
  
  if (!is.na(match[1, 1])) {
    
    category <- unname(
      category_descriptions[match[1, 3]]
    )
    
    scope <- unname(
      scope_descriptions[match[1, 2]]
    )
    
    if (anyNA(c(category, scope))) {
      return(NA_character_)
    }
    
    return(paste0(
      "Number of distinct primary other reports classified under ",
      category, ", ", scope,
      " on the event date."
    ))
  }
  
  # Retrospective station and regional report totals.
  match <- str_match(
    variable,
    "^retro_(station|regional)_(.+)_report_count$"
  )
  
  if (!is.na(match[1, 1])) {
    
    location <- if (match[1, 2] == "station") {
      "associated with this station"
    } else {
      "across the study region"
    }
    
    group <- unname(
      group_descriptions[match[1, 3]]
    )
    
    if (is.na(group)) {
      return(NA_character_)
    }
    
    return(paste0(
      "Number of distinct ", group,
      " reports ", location,
      " on the event date."
    ))
  }
  
  # Retrospective geographical exposure and report group counts.
  match <- str_match(
    variable,
    "^retro_(.+)_(primary_other_report|planned|recovery_or_mixed|secondary)_count$"
  )
  
  if (!is.na(match[1, 1])) {
    
    exposure <- unname(
      exposure_descriptions[match[1, 2]]
    )
    
    group <- unname(
      group_descriptions[match[1, 3]]
    )
    
    if (anyNA(c(exposure, group))) {
      return(NA_character_)
    }
    
    return(paste0(
      "Number of distinct ", group,
      " reports associated with this station ",
      exposure, " on the event date."
    ))
  }
  
  
  # 14.6 Describe publication-aware historical features -----
  
  # Prior1d counts announcements published exactly one day
  # earlier. Prior7d counts announcements published across
  # the preceding seven days, excluding the target date.
  
  match <- str_match(
    variable,
    "^prior(1|7)d_(station|regional)_(.+)_count$"
  )
  
  if (!is.na(match[1, 1])) {
    
    time_window <- if (match[1, 2] == "1") {
      "published exactly one calendar day before the target date"
    } else {
      paste(
        "published during the seven calendar days",
        "before the target date, excluding the target date"
      )
    }
    
    location <- if (match[1, 3] == "station") {
      "associated with this station"
    } else {
      "across the study region"
    }
    
    feature <- match[1, 4]
    
    if (feature == "total") {
      
      detail <- "qualifying primary announcements"
      
    } else if (str_starts(feature, "cat_")) {
      
      category <- str_remove(feature, "^cat_")
      
      category <- unname(
        category_descriptions[category]
      )
      
      if (is.na(category)) {
        return(NA_character_)
      }
      
      detail <- paste(
        "primary other announcements classified under",
        category
      )
      
    } else if (str_starts(feature, "group_")) {
      
      group <- str_remove(feature, "^group_")
      
      group <- unname(
        group_descriptions[group]
      )
      
      if (is.na(group)) {
        return(NA_character_)
      }
      
      detail <- paste(
        group, "announcements"
      )
      
    } else if (str_starts(feature, "exposure_")) {
      
      exposure <- str_remove(
        feature, "^exposure_"
      )
      
      exposure <- unname(
        exposure_descriptions[exposure]
      )
      
      if (is.na(exposure)) {
        return(NA_character_)
      }
      
      detail <- "qualifying primary announcements"
      
      location <- paste(
        location, exposure
      )
      
    } else {
      
      return(NA_character_)
    }
    
    return(paste0(
      "Number of distinct ", detail, " ",
      location, " ", time_window, "."
    ))
  }
  
  
  # 14.7 Describe advance scheduled disruption features ------
  
  # Scheduled features count advance announcements for the
  # target event date, not announcements published on that date.
  
  match <- str_match(
    variable,
    "^scheduled_(station|regional)_(.+)_count$"
  )
  
  if (!is.na(match[1, 1])) {
    
    location <- if (match[1, 2] == "station") {
      "associated with this station"
    } else {
      "across the study region"
    }
    
    feature <- match[1, 3]
    
    if (feature != "total") {
      
      exposure <- str_remove(
        feature, "^exposure_"
      )
      
      exposure <- unname(
        exposure_descriptions[exposure]
      )
      
      if (is.na(exposure)) {
        return(NA_character_)
      }
      
      location <- paste(
        location, exposure
      )
    }
    
    return(paste0(
      "Number of distinct announcements of planned disruptions ",
      location,
      " scheduled for the target date and published before that date."
    ))
  }
  
  # Require an explicit description for unrecognized features.
  NA_character_
}


# 14.8 Add and validate descriptions -------------------------

# Zero disruption counts indicate no corresponding collected
# report, rather than confirmed absence of actual disruptions.

feature_dictionary <- feature_dictionary %>%
  mutate(
    description = vapply(
      variable,
      describe_variable,
      character(1),
      USE.NAMES = FALSE
    )
  ) %>%
  mutate(
    description = if_else(
      variable %in% all_disruption_columns,
      paste0(
        description,
        " Zero means no corresponding collected report was detected, not necessarily no actual disruption."
      ),
      description
    )
  ) %>%
  relocate(description, .after = variable)

missing_descriptions <- feature_dictionary %>%
  filter(
    is.na(description) |
      description == "" |
      str_detect(description, "\\bNA\\b")
  )

print(missing_descriptions)

stopifnot(
  nrow(missing_descriptions) == 0,
  nrow(feature_dictionary) == ncol(rapidrail_integrated_master),
  anyDuplicated(feature_dictionary$variable) == 0,
  identical(
    feature_dictionary$variable,
    names(rapidrail_integrated_master)
  )
)

message(
  "Feature descriptions completed: ",
  nrow(feature_dictionary),
  " variables."
)

feature_dictionary_summary <- feature_dictionary %>%
  count(feature_family, name = "variables")


# 15. Audit missing values and feature sparsity -------------

missing_value_audit <- tibble(
  variable = names(rapidrail_integrated_master),
  missing_values = map_int(
    rapidrail_integrated_master, ~ sum(is.na(.x))
  )
) %>%
  mutate(
    missing_percentage = round(100 * missing_values / original_row_count, 5)
  ) %>%
  arrange(desc(missing_values))

eligible_rows <- rapidrail_integrated_master$eligible_for_modelling

stopifnot(!anyNA(eligible_rows), any(eligible_rows))

# Validate disruption counts before calculating sparsity.

stopifnot(all(map_lgl(
  rapidrail_integrated_master[all_disruption_columns],
  function(x) {
    if (inherits(x, "integer64")) x <- as.numeric(x)
    
    is.numeric(x) &&
      !anyNA(x) &&
      all(is.finite(x)) &&
      all(x >= 0) &&
      all(x == floor(x))
  }
)))

# Retain sparse and all-zero features for training-stage
# feature selection rather than removing them during integration.

integrated_disruption_feature_profile <- map_dfr(
  all_disruption_columns,
  function(column) {
    x <- as.numeric(rapidrail_integrated_master[[column]][eligible_rows])
    
    tibble(
      variable = column,
      nonzero_values = sum(x > 0),
      maximum_count = max(x),
      total_count = sum(x),
      nonzero_percentage = round(100 * mean(x > 0), 5),
      all_zero = all(x == 0)
    )
  }
) %>%
  left_join(
    feature_dictionary %>% select(variable, feature_family),
    by = "variable"
  )

integrated_feature_sparsity_summary <-
  integrated_disruption_feature_profile %>%
  group_by(feature_family) %>%
  summarise(
    total_features = n(),
    nonzero_features = sum(!all_zero),
    all_zero_features = sum(all_zero),
    .groups = "drop"
  )


# 16. Summarise modelling population ------------------------

modelling_population_summary <- rapidrail_integrated_master %>%
  summarise(
    total_station_days = n(),
    operational_station_days = sum(is_operational),
    modelling_eligible_station_days = sum(eligible_for_modelling),
    paired_comparison_station_days = sum(eligible_for_paired_model_comparison),
    modelling_excluded_station_days = sum(!eligible_for_modelling),
    
    eligible_with_event_day_report = sum(
      eligible_for_modelling & retro_station_total_report_count > 0
    ),
    
    eligible_with_prior1d_report = sum(
      eligible_for_modelling & prior1d_station_total_count > 0
    ),
    
    eligible_with_prior7d_report = sum(
      eligible_for_modelling & prior7d_station_total_count > 0
    ),
    
    eligible_with_scheduled_report = sum(
      eligible_for_modelling & scheduled_station_total_count > 0
    ),
    
    observations_after_common_period = sum(date > comparison_end)
  )

annual_integrated_summary <- rapidrail_integrated_master %>%
  group_by(year) %>%
  summarise(
    station_days = n(),
    calendar_dates = n_distinct(date),
    stations = n_distinct(origin),
    eligible_station_days = sum(eligible_for_modelling),
    paired_comparison_station_days = sum(eligible_for_paired_model_comparison),
    eligible_ridership_total = sum(daily_ridership[eligible_for_modelling]),
    
    station_days_with_reports = sum(
      eligible_for_modelling & retro_station_total_report_count > 0
    ),
    
    station_days_with_prior7d_reports = sum(
      eligible_for_modelling & prior7d_station_total_count > 0
    ),
    
    .groups = "drop"
  )


# 17. Validate final analytical dataset ---------------------

# Previous-day report counts cannot exceed seven-day counts.

for (column in grep("^prior1d_", forecast_disruption_columns, value = TRUE)) {
  corresponding_column <- sub("^prior1d_", "prior7d_", column)
  
  stopifnot(
    corresponding_column %in% names(rapidrail_integrated_master),
    all(
      rapidrail_integrated_master[[column]] <=
        rapidrail_integrated_master[[corresponding_column]]
    )
  )
}

final_ridership_check <- rapidrail_integrated_master %>%
  select(date, origin, daily_ridership)

expected_eligibility <- ridership_station_day_eligibility %>%
  arrange(date, origin) %>%
  pull(eligible_for_modelling)

expected_paired_eligibility <- eligible_rows &
  rapidrail_integrated_master$in_common_report_period &
  rapidrail_integrated_master$prior7d_window_within_report_period

# Confirm that integration preserves analytical keys,
# ridership values and operational eligibility.

stopifnot(
  nrow(rapidrail_integrated_master) == original_row_count,
  anyDuplicated(rapidrail_integrated_master[c("date", "origin")]) == 0,
  anyDuplicated(names(rapidrail_integrated_master)) == 0,
  
  all(map_lgl(
    names(original_ridership_check),
    ~ same_values(
      final_ridership_check[[.x]],
      original_ridership_check[[.x]]
    )
  )),
  
  !anyNA(rapidrail_integrated_master[
    c("daily_ridership", "latitude", "longitude", "rail_line")
  ]),
  
  same_values(eligible_rows, expected_eligibility),
  
  same_values(
    rapidrail_integrated_master$eligible_for_paired_model_comparison,
    expected_paired_eligibility
  ),
  
  nrow(feature_dictionary) == ncol(rapidrail_integrated_master)
)

integration_join_audit <- tibble(
  stage = c(
    "Original ridership",
    "Operational eligibility",
    "Final Spark integration"
  ),
  
  rows = c(
    nrow(daily_origin),
    nrow(ridership_station_day_eligibility),
    nrow(rapidrail_integrated_master)
  ),
  
  columns = c(
    ncol(daily_origin),
    ncol(ridership_station_day_eligibility),
    ncol(rapidrail_integrated_master)
  )
)

final_dataset_summary <- tibble(
  total_rows = nrow(rapidrail_integrated_master),
  total_columns = ncol(rapidrail_integrated_master),
  station_identifiers = n_distinct(rapidrail_integrated_master$origin),
  distinct_dates = n_distinct(rapidrail_integrated_master$date),
  first_date = min(rapidrail_integrated_master$date),
  last_date = max(rapidrail_integrated_master$date),
  modelling_eligible_rows = sum(eligible_rows),
  paired_comparison_rows = sum(
    rapidrail_integrated_master$eligible_for_paired_model_comparison
  ),
  retrospective_disruption_features = length(retrospective_feature_columns),
  publication_aware_disruption_features = length(forecast_disruption_columns),
  historical_ridership_features = length(ridership_lag_columns),
  baseline_predictor_candidates = length(baseline_predictor_candidates),
  disruption_aware_predictor_candidates = length(disruption_aware_predictor_candidates)
)

# Validate against the actual source population rather than
# requiring fixed record counts from an older data snapshot.

stopifnot(
  final_dataset_summary$total_rows == original_row_count,
  final_dataset_summary$station_identifiers == n_distinct(daily_origin$origin),
  final_dataset_summary$distinct_dates == n_distinct(daily_origin$date),
  final_dataset_summary$modelling_eligible_rows ==
    sum(ridership_station_day_eligibility$eligible_for_modelling)
)

if (
  final_dataset_summary$station_identifiers != 166L ||
  length(retrospective_feature_columns) != 123L ||
  length(forecast_disruption_columns) != 95L
) {
  warning("Integrated station or feature coverage differs from reference values.")
}


# 18. Export final analytical dataset -----------------------

# Store the final dataset in compressed Parquet format
# for downstream analysis and predictive modelling.

final_parquet_file <-
  "01_data/processed/rapidrail_integrated_station_daily_2023_2026.parquet"

dictionary_file <-
  "04_documentation/data_dictionary/rapidrail_integrated_feature_dictionary.csv"

predictor_file <-
  "01_data/reference/rapidrail_integrated_predictor_groups.rds"

audit_file <-
  "03_outputs/audit/rapidrail_final_integration_audit.rds"

message("Exporting final analytical dataset...")

write_parquet(
  rapidrail_integrated_master,
  final_parquet_file,
  compression = "snappy"
)

write.csv(feature_dictionary, dictionary_file, row.names = FALSE)

saveRDS(
  list(
    target = "daily_ridership",
    primary_key = c("date", "origin"),
    baseline_predictor_candidates = baseline_predictor_candidates,
    disruption_aware_predictor_candidates = disruption_aware_predictor_candidates,
    retrospective_predictor_candidates = retrospective_predictor_candidates,
    retrospective_features = retrospective_feature_columns,
    publication_aware_features = forecast_disruption_columns,
    historical_ridership_features = ridership_lag_columns
  ),
  predictor_file
)


# 19. Save integration audit -------------------------------

saveRDS(
  list(
    processing_engine = "Apache Spark SQL and R",
    spark_execution_plan = spark_execution_plan,
    input_summary = integration_input_summary,
    join_key_audit = join_key_audit,
    study_coverage = study_coverage_summary,
    join_audit = integration_join_audit,
    feature_merge_audit = feature_merge_audit,
    lag_validation = lag_validation_audit,
    missing_value_audit = missing_value_audit,
    feature_dictionary_summary = feature_dictionary_summary,
    feature_sparsity = integrated_disruption_feature_profile,
    feature_sparsity_summary = integrated_feature_sparsity_summary,
    modelling_population = modelling_population_summary,
    annual_summary = annual_integrated_summary,
    dataset_summary = final_dataset_summary,
    spatial_threshold_m = 400,
    sensitivity_thresholds_m = c(200, 500),
    forecast_horizon_days = 1L,
    publication_history_windows = c(1L, 7L),
    
    retrospective_zero_interpretation =
      "No corresponding collected report detected",
    
    historical_gtfs_limitation =
      "Current network snapshot used for historical simulation"
  ),
  audit_file
)


# 20. Validate exported files ------------------------------

# Reload essential columns to confirm that the final
# Parquet export preserves the analytical dataset.

export_check_columns <- c(
  "date", "origin", "daily_ridership",
  "eligible_for_modelling",
  "eligible_for_paired_model_comparison"
)

exported_dataset_check <- read_parquet(
  final_parquet_file,
  col_select = all_of(export_check_columns)
)

stopifnot(
  nrow(exported_dataset_check) == original_row_count,
  all(map_lgl(
    export_check_columns,
    ~ same_values(
      exported_dataset_check[[.x]],
      rapidrail_integrated_master[[.x]]
    )
  ))
)

final_output_files <- c(
  final_parquet_file,
  dictionary_file,
  predictor_file,
  audit_file
)

final_output_validation <- tibble(
  file = final_output_files,
  saved = file.exists(final_output_files),
  size_mb = round(file.info(final_output_files)$size / 1024^2, 3)
)

stopifnot(
  all(final_output_validation$saved),
  all(file.info(final_output_files)$size > 0)
)

print(study_coverage_summary)
print(integration_join_audit)
print(feature_merge_audit)
print(lag_validation_audit)
print(modelling_population_summary)
print(feature_dictionary_summary)
print(integrated_feature_sparsity_summary)
print(annual_integrated_summary)
print(final_dataset_summary)
print(final_output_validation)

message("SPARK SQL DATASET INTEGRATION COMPLETED.")
message("READY FOR EXPLORATORY DATA ANALYSIS.")