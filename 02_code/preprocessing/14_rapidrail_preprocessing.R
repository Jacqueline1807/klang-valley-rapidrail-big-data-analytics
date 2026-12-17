
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 14_rapidrail_preprocessing.R
# Purpose: Validate and standardise Rapid Rail OD records
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(sparklyr)
library(DBI)


# 1. Verify Spark connection --------------------------------

# The Rapid Rail dataset must be registered in Spark
# before preprocessing can begin.

stopifnot(
  exists("sc"),
  spark_connection_is_open(sc),
  dbExistsTable(sc, "rapidrail_raw")
)


# 2. Validate dataset structure -----------------------------

# Confirm that the dataset contains all required fields.

required_columns <- c(
  "date",
  "origin",
  "destination",
  "ridership"
)

# Retrieve column names and data types using Spark SQL.

rail_schema <- dbGetQuery(
  sc,
  "DESCRIBE rapidrail_raw"
)

rail_columns <- rail_schema$col_name

print(rail_schema)

stopifnot(
  all(required_columns %in% rail_columns)
)


# 3. Standardise dates --------------------------------------

# Use Malaysian local time for calendar date processing.

dbExecute(
  sc,
  "SET spark.sql.session.timeZone=Asia/Kuala_Lumpur"
)

# Ensure that dates are stored as calendar dates.
# The original raw data remains unchanged.

dbExecute(
  sc,
  "
  CREATE OR REPLACE TEMP VIEW rapidrail_dated AS
  SELECT
      CAST(date AS DATE) AS date,
      origin,
      destination,
      ridership
  FROM rapidrail_raw
  "
)


# 4. Examine raw dataset coverage ---------------------------

# Calculate dataset size and date coverage within Spark.
# Only the aggregated summary is returned to R.

raw_rail_summary <- dbGetQuery(
  sc,
  "
  SELECT
      COUNT(*) AS total_records,
      CAST(MIN(date) AS STRING) AS minimum_date,
      CAST(MAX(date) AS STRING) AS maximum_date,
      SUM(
          CASE WHEN date IS NULL THEN 1 ELSE 0 END
      ) AS missing_dates
  FROM rapidrail_dated
  "
)

print(raw_rail_summary)

# Missing or invalid dates must be resolved before analysis.

stopifnot(
  raw_rail_summary$total_records > 0,
  raw_rail_summary$missing_dates == 0
)


# 5. Define the study period --------------------------------

# Restrict analysis to the selected ridership study period.
# This ensures consistent analytical coverage.

study_start <- "2023-01-01"
study_end <- "2026-10-07"

dbExecute(
  sc,
  sprintf(
    "
    CREATE OR REPLACE TEMP VIEW rapidrail_study AS
    SELECT
        date,
        origin,
        destination,
        ridership
    FROM rapidrail_dated
    WHERE date BETWEEN DATE '%s' AND DATE '%s'
    ",
    study_start,
    study_end
  )
)


# 6. Validate study-period records --------------------------

# Check for missing station identifiers, missing ridership,
# negative ridership and non-integer passenger counts.

rail_quality_summary <- dbGetQuery(
  sc,
  "
  SELECT
      COUNT(*) AS total_records,

      CAST(MIN(date) AS STRING) AS minimum_date,
      CAST(MAX(date) AS STRING) AS maximum_date,

      SUM(
          CASE WHEN origin IS NULL
              OR TRIM(origin) = ''
          THEN 1 ELSE 0 END
      ) AS missing_origin,

      SUM(
          CASE WHEN destination IS NULL
              OR TRIM(destination) = ''
          THEN 1 ELSE 0 END
      ) AS missing_destination,

      SUM(
          CASE WHEN ridership IS NULL
          THEN 1 ELSE 0 END
      ) AS missing_ridership,

      SUM(
          CASE WHEN ridership < 0
          THEN 1 ELSE 0 END
      ) AS negative_ridership,

      SUM(
          CASE WHEN ridership <> FLOOR(ridership)
          THEN 1 ELSE 0 END
      ) AS non_integer_ridership,

      SUM(
          CASE WHEN ridership = 0
          THEN 1 ELSE 0 END
      ) AS zero_ridership

  FROM rapidrail_study
  "
)

print(rail_quality_summary)

# Stop processing if critical data quality issues exist.
# Zero ridership observations are retained.

stopifnot(
  rail_quality_summary$total_records > 0,
  rail_quality_summary$missing_origin == 0,
  rail_quality_summary$missing_destination == 0,
  rail_quality_summary$missing_ridership == 0,
  rail_quality_summary$negative_ridership == 0,
  rail_quality_summary$non_integer_ridership == 0,
  rail_quality_summary$minimum_date == study_start,
  rail_quality_summary$maximum_date == study_end
)


# 7. Examine annual dataset coverage ------------------------

# Calculate annual record counts and distinct calendar dates.

rail_year_summary <- dbGetQuery(
  sc,
  "
  SELECT
      YEAR(date) AS year,
      COUNT(*) AS total_records,
      COUNT(DISTINCT date) AS unique_dates
  FROM rapidrail_study
  GROUP BY YEAR(date)
  ORDER BY year
  "
)

print(rail_year_summary)

# Compare observed date coverage against the study calendar.

expected_dates <- data.frame(
  date = seq.Date(
    as.Date(study_start),
    as.Date(study_end),
    by = "day"
  )
)

expected_year_summary <- aggregate(
  date ~ year,
  data = transform(
    expected_dates,
    year = as.integer(format(date, "%Y"))
  ),
  FUN = length
)

names(expected_year_summary)[2] <- "expected_dates"

rail_year_summary <- merge(
  expected_year_summary,
  rail_year_summary,
  by = "year",
  all = TRUE
)

rail_year_summary$missing_dates <-
  rail_year_summary$expected_dates -
  rail_year_summary$unique_dates

print(rail_year_summary)

# Confirm that every calendar date in the study period
# is represented in the dataset.

stopifnot(
  !anyNA(rail_year_summary$missing_dates),
  all(rail_year_summary$missing_dates == 0)
)


# 8. Examine aggregate station records ----------------------

# A0: All Stations represents aggregated ridership totals,
# rather than an individual physical station.

rail_aggregate_summary <- dbGetQuery(
  sc,
  "
  SELECT
      COUNT(*) AS total_records,

      SUM(
          CASE WHEN origin = 'A0: All Stations'
          THEN 1 ELSE 0 END
      ) AS origin_all,

      SUM(
          CASE WHEN destination = 'A0: All Stations'
          THEN 1 ELSE 0 END
      ) AS destination_all,

      SUM(
          CASE WHEN origin = 'A0: All Stations'
              AND destination = 'A0: All Stations'
          THEN 1 ELSE 0 END
      ) AS both_all

  FROM rapidrail_study
  "
)

print(rail_aggregate_summary)

# Retain aggregate records to validate reported station
# totals against individual OD trips during aggregation.

stopifnot(
  rail_aggregate_summary$destination_all > 0
)


# 9. Register the validated dataset -------------------------

# Create the validated Spark view for subsequent
# station-level ridership aggregation.

dbExecute(
  sc,
  "
  CREATE OR REPLACE TEMP VIEW rapidrail_validated AS
  SELECT
      date,
      origin,
      destination,
      ridership
  FROM rapidrail_study
  "
)

stopifnot(
  dbExistsTable(sc, "rapidrail_validated")
)

# Convert dates to strings only for the R Console preview.
# The validated Spark view retains its DATE data type.

print(
  dbGetQuery(
    sc,
    "
    SELECT
        CAST(date AS STRING) AS date,
        origin,
        destination,
        ridership
    FROM rapidrail_validated
    LIMIT 10
    "
  )
)


# 10. Record dataset coverage changes -----------------------

# The expected record count provides a reference for
# detecting changes in the source dataset.

expected_records <- 23711650

actual_records <- as.numeric(
  rail_quality_summary$total_records
)

if (actual_records != expected_records) {
  warning(
    "Study-period record count differs from the reference count. ",
    "Inspect dataset coverage before proceeding."
  )
}


# 11. Save preprocessing audit -----------------------------

# Save validation results without collecting the complete
# origin-destination dataset into R.

saveRDS(
  list(
    schema = rail_schema,
    study_start = study_start,
    study_end = study_end,
    expected_records = expected_records,
    actual_records = actual_records,
    raw_summary = raw_rail_summary,
    quality_summary = rail_quality_summary,
    annual_summary = rail_year_summary,
    aggregate_summary = rail_aggregate_summary
  ),
  "03_outputs/audit/rapidrail_preprocessing_audit.rds"
)

message("Rapid Rail preprocessing completed.")
message("Validated records: ", actual_records)
message("Spark view: rapidrail_validated")