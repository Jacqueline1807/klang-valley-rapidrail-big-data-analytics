
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 16_rapidrail_aggregation.R
# Purpose: Aggregate OD ridership into daily station demand
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(sparklyr)
library(DBI)
library(dplyr)
library(arrow)


# 1. Verify Spark connection --------------------------------

# Use the validated Spark view created during preprocessing.
stopifnot(
  exists("sc"),
  spark_connection_is_open(sc),
  dbExistsTable(sc, "rapidrail_validated")
)


# 2. Aggregate and validate origin ridership ----------------

# Group records by calendar date and origin station.
#
# Reported total:
# Ridership where destination is "A0: All Stations".
#
# Calculated total:
# Sum of ridership across individual destinations.
#
# Exclude aggregate origins because they do not represent
# individual physical stations.

origin_validation <- dbGetQuery(
  sc,
  "
  SELECT
      CAST(date AS STRING) AS date,
      origin,

      SUM(
          CASE WHEN destination = 'A0: All Stations'
          THEN ridership ELSE 0 END
      ) AS reported_total,

      SUM(
          CASE WHEN destination <> 'A0: All Stations'
          THEN ridership ELSE 0 END
      ) AS calculated_total,

      SUM(
          CASE WHEN destination = 'A0: All Stations'
          THEN 1 ELSE 0 END
      ) AS reported_row_count,

      SUM(
          CASE WHEN destination <> 'A0: All Stations'
          THEN 1 ELSE 0 END
      ) AS od_row_count

  FROM rapidrail_validated

  WHERE origin <> 'A0: All Stations'

  GROUP BY date, origin
  "
)

# Convert the aggregated results into standard R types.
origin_validation <- origin_validation %>%
  mutate(
    date = as.Date(date),
    reported_total = as.numeric(reported_total),
    calculated_total = as.numeric(calculated_total),
    reported_row_count = as.numeric(reported_row_count),
    od_row_count = as.numeric(od_row_count),
    
    # Compare the reported and calculated station totals.
    has_reported_total = reported_row_count > 0,
    difference = reported_total - calculated_total
  )

stopifnot(nrow(origin_validation) > 0L)


# 3. Summarise station-level validation ---------------------

validation_summary <- origin_validation %>%
  summarise(
    total_station_days = n(),
    with_reported_total = sum(has_reported_total),
    without_reported_total = sum(!has_reported_total),
    
    duplicate_reported_totals = sum(
      reported_row_count > 1L
    ),
    
    without_od_records = sum(od_row_count == 0L),
    
    exact_matches = sum(
      has_reported_total & difference == 0
    ),
    
    mismatches = sum(
      has_reported_total & difference != 0
    ),
    
    maximum_difference = max(abs(difference))
  )

print(validation_summary)

# Identify station-days with invalid or inconsistent totals.
validation_failures <- origin_validation %>%
  filter(
    reported_row_count != 1L |
      od_row_count == 0L |
      difference != 0
  )

# Save validation evidence before enforcing the checks.
saveRDS(
  list(
    origin_validation = origin_validation,
    validation_summary = validation_summary,
    validation_failures = validation_failures
  ),
  "03_outputs/audit/rapidrail_aggregation_audit.rds"
)

# Stop if any station-day contains missing, duplicated
# or inconsistent aggregate ridership totals.
stopifnot(
  !anyNA(origin_validation),
  anyDuplicated(origin_validation[c("date", "origin")]) == 0L,
  nrow(validation_failures) == 0L,
  validation_summary$exact_matches ==
    validation_summary$total_station_days
)


# 4. Construct daily origin ridership ----------------------

# Retain the officially reported station totals after
# confirming that they match the calculated OD totals.
#
# Only aggregate destination records are used to prevent
# double counting of passengers.

daily_origin <- origin_validation %>%
  transmute(
    date,
    origin,
    daily_ridership = reported_total
  ) %>%
  arrange(date, origin)


# 5. Validate the daily ridership dataset -------------------

# Each station must have at most one observation per date.
stopifnot(
  nrow(daily_origin) == nrow(origin_validation),
  !anyNA(daily_origin),
  anyDuplicated(daily_origin[c("date", "origin")]) == 0L,
  all(daily_origin$daily_ridership >= 0),
  all(daily_origin$daily_ridership ==
        floor(daily_origin$daily_ridership))
)

# Summarise the final station-day dataset.
daily_origin_summary <- daily_origin %>%
  summarise(
    total_records = n(),
    unique_stations = n_distinct(origin),
    unique_dates = n_distinct(date),
    minimum_date = min(date),
    maximum_date = max(date),
    zero_ridership_records = sum(daily_ridership == 0),
    total_ridership = sum(daily_ridership)
  )

print(daily_origin_summary)


# 6. Examine annual station coverage -----------------------

# Calculate station and date coverage by year.
annual_ridership_summary <- daily_origin %>%
  mutate(year = format(date, "%Y")) %>%
  group_by(year) %>%
  summarise(
    unique_stations = n_distinct(origin),
    unique_dates = n_distinct(date),
    station_day_records = n(),
    total_ridership = sum(daily_ridership),
    .groups = "drop"
  )

print(annual_ridership_summary)


# 7. Examine changes in station availability ---------------

# Identify stations present in 2024 but absent in 2025.
# Changes in station coverage may reflect network changes
# or differences in the published source data.

stations_2024 <- daily_origin %>%
  filter(format(date, "%Y") == "2024") %>%
  distinct(origin)

stations_2025 <- daily_origin %>%
  filter(format(date, "%Y") == "2025") %>%
  distinct(origin)

stations_2026 <- daily_origin %>%
  filter(format(date, "%Y") == "2026") %>%
  distinct(origin)

missing_stations_2025 <- anti_join(
  stations_2024,
  stations_2025,
  by = "origin"
)

# Identify previously absent stations appearing in 2026.
returning_stations_2026 <- inner_join(
  missing_stations_2025,
  stations_2026,
  by = "origin"
)

print(missing_stations_2025)
print(returning_stations_2026)


# 8. Examine Shah Alam Line ridership -----------------------

# Inspect station records with the SA prefix.
# Preserve zero values until operational eligibility
# is established using station opening information.

shah_alam_records <- daily_origin %>%
  filter(grepl("^SA[0-9]+:", origin))

shah_alam_summary <- shah_alam_records %>%
  mutate(year = format(date, "%Y")) %>%
  group_by(year) %>%
  summarise(
    stations = n_distinct(origin),
    total_ridership = sum(daily_ridership),
    nonzero_records = sum(daily_ridership > 0),
    maximum_ridership = max(daily_ridership),
    .groups = "drop"
  )

print(shah_alam_summary)

# Examine the first and last positive ridership dates.
# Positive ridership alone does not establish the official
# operational opening date of a station.

shah_alam_positive_dates <- shah_alam_records %>%
  filter(daily_ridership > 0) %>%
  summarise(
    first_positive_date = if (n() > 0L) {
      min(date)
    } else {
      as.Date(NA_character_)
    },
    
    last_positive_date = if (n() > 0L) {
      max(date)
    } else {
      as.Date(NA_character_)
    },
    
    stations_with_positive_ridership = n_distinct(origin),
    total_positive_records = n()
  )

print(shah_alam_positive_dates)


# 9. Compare expected dataset dimensions -------------------

# Reference dimensions are used to identify possible
# differences in the published ridership dataset.

expected_station_days <- 226926L
expected_stations <- 166L

if (
  nrow(daily_origin) != expected_station_days |
  n_distinct(daily_origin$origin) != expected_stations
) {
  warning(
    "Station-day dataset dimensions differ from expected values. ",
    "Review source coverage before proceeding."
  )
}


# 10. Export daily station ridership -----------------------

# Parquet provides efficient columnar storage for
# subsequent processing and integration.

output_path <- paste0(
  "01_data/processed/",
  "rapidrail_daily_origin_2023_2026.parquet"
)

write_parquet(
  daily_origin,
  output_path
)

stopifnot(file.exists(output_path))


# 11. Save aggregation audit -------------------------------

saveRDS(
  list(
    origin_validation = origin_validation,
    validation_summary = validation_summary,
    validation_failures = validation_failures,
    daily_origin_summary = daily_origin_summary,
    annual_summary = annual_ridership_summary,
    missing_stations_2025 = missing_stations_2025,
    returning_stations_2026 = returning_stations_2026,
    shah_alam_summary = shah_alam_summary,
    shah_alam_positive_dates = shah_alam_positive_dates,
    expected_station_days = expected_station_days,
    expected_stations = expected_stations
  ),
  "03_outputs/audit/rapidrail_aggregation_audit.rds"
)

message("Rapid Rail aggregation completed.")
message("Station-day records: ", nrow(daily_origin))
message("Unique stations: ", n_distinct(daily_origin$origin))
message("Output saved to: ", output_path)
