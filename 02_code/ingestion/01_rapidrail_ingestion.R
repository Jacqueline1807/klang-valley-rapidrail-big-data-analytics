
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 01_rapidrail_ingestion.R
# Purpose: Ingest Rapid Rail data using Apache Arrow and Spark
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(arrow)
library(sparklyr)
library(DBI)


# 1. Validate Spark connection ------------------------------

stopifnot(
  exists("sc"),
  spark_connection_is_open(sc)
)

sql_test <- dbGetQuery(
  sc,
  "SELECT 1 + 1 AS result"
)

stopifnot(sql_test$result == 2)

# Use Malaysian time for daily ridership analysis.

dbExecute(
  sc,
  "SET spark.sql.session.timeZone=Asia/Kuala_Lumpur"
)

# Use the non-vectorized Parquet reader for compatibility.

dbExecute(
  sc,
  "SET spark.sql.parquet.enableVectorizedReader=false"
)


# 2. Download raw Rapid Rail datasets -----------------------

years <- 2023:2026

raw_rail_dir <- file.path(
  data_dir, "raw", "rapidrail"
)

dir.create(
  raw_rail_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

base_url <- "https://storage.data.gov.my/transportation/rail/"

rail_files <- paste0(
  "rapidrail_", years, "_daily.parquet"
)

rail_urls <- paste0(
  base_url, rail_files
)

rail_paths <- file.path(
  raw_rail_dir, rail_files
)

options(timeout = 600)

# Preserve existing raw datasets to maintain reproducibility.

for (j in seq_along(years)) {
  
  if (!file.exists(rail_paths[j])) {
    
    message("Downloading Rapid Rail ", years[j], "...")
    
    temp_file <- paste0(rail_paths[j], ".part")
    
    status <- download.file(
      url = rail_urls[j],
      destfile = temp_file,
      mode = "wb",
      method = "libcurl"
    )
    
    stopifnot(
      status == 0,
      file.size(temp_file) > 0
    )
    
    stopifnot(
      file.rename(temp_file, rail_paths[j])
    )
    
  } else {
    
    message("Rapid Rail ", years[j], " already exists.")
    
  }
}

stopifnot(
  all(file.exists(rail_paths)),
  all(file.size(rail_paths) > 0)
)

rail_download_summary <- data.frame(
  year = years,
  file = rail_files,
  size_mb = round(file.size(rail_paths) / 1024^2, 2)
)

print(rail_download_summary)


# 3. Prepare local staging directory -----------------------

# Standardised Parquet files are stored outside OneDrive
# to avoid interference from cloud synchronisation.
# Original raw files remain unchanged.

local_rail_dir <- file.path(
  Sys.getenv("LOCALAPPDATA"),
  "BDA",
  "rapidrail_standardized"
)

dir.create(
  local_rail_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

local_rail_paths <- file.path(
  local_rail_dir,
  rail_files
)


# 4. Standardise annual datasets using Apache Arrow ---------

# Process one annual dataset at a time to reduce memory
# consumption instead of loading all four years into R.

standardize_rail <- function(input_path, output_path, year) {
  
  message("Standardising Rapid Rail ", year, "...")
  
  annual_data <- arrow::read_parquet(
    input_path
  )
  
  required_columns <- c(
    "date",
    "origin",
    "destination",
    "ridership"
  )
  
  stopifnot(
    all(required_columns %in% names(annual_data))
  )
  
  # Convert timestamps into calendar dates because the
  # dataset represents daily rather than hourly ridership.
  
  annual_data$date <- as.Date(
    annual_data$date,
    tz = "Asia/Kuala_Lumpur"
  )
  
  # Record original statistics for cross-engine validation.
  
  annual_summary <- data.frame(
    year = year,
    total_records = nrow(annual_data),
    total_ridership = sum(
      annual_data$ridership,
      na.rm = TRUE
    ),
    first_date = as.character(
      min(annual_data$date, na.rm = TRUE)
    ),
    last_date = as.character(
      max(annual_data$date, na.rm = TRUE)
    )
  )
  
  # Re-encode using a Spark-readable Parquet format.
  
  arrow::write_parquet(
    annual_data,
    sink = output_path,
    version = "1.0",
    compression = "snappy"
  )
  
  stopifnot(
    file.exists(output_path),
    file.size(output_path) > 0
  )
  
  print(annual_summary)
  
  # Release annual data before processing the next year.
  
  rm(annual_data)
  gc(verbose = FALSE)
  
  annual_summary
}

arrow_annual_summary <- do.call(
  rbind,
  lapply(
    seq_along(years),
    function(j) {
      
      standardize_rail(
        input_path = rail_paths[j],
        output_path = local_rail_paths[j],
        year = years[j]
      )
      
    }
  )
)

message("All annual Parquet files standardised.")

print(arrow_annual_summary)


# 5. Register combined dataset in Apache Spark -------------

spark_rail_paths <- paste0(
  "file:///",
  normalizePath(
    local_rail_paths,
    winslash = "/",
    mustWork = TRUE
  )
)

# UNION ALL preserves every observation from each year
# without removing duplicate records during ingestion.

annual_queries <- paste0(
  "SELECT date, origin, destination, ridership ",
  "FROM parquet.`",
  spark_rail_paths,
  "`"
)

ingestion_sql <- paste0(
  "CREATE OR REPLACE TEMP VIEW rapidrail_raw AS\n",
  paste(
    annual_queries,
    collapse = "\nUNION ALL\n"
  )
)

message("Registering combined Rapid Rail dataset...")

dbExecute(
  sc,
  ingestion_sql
)

message("Spark view rapidrail_raw registered.")


# 6. Inspect Spark schema ----------------------------------

rapidrail_schema <- dbGetQuery(
  sc,
  "DESCRIBE rapidrail_raw"
)

print(rapidrail_schema)

stopifnot(
  all(
    c("date", "origin", "destination", "ridership") %in%
      rapidrail_schema$col_name
  )
)


# 7. Preview Spark dataset ---------------------------------

rapidrail_preview <- dbGetQuery(
  sc,
  "
  SELECT
    CAST(date AS STRING) AS date,
    origin,
    destination,
    ridership
  FROM rapidrail_raw
  LIMIT 5
  "
)

print(rapidrail_preview)

stopifnot(
  nrow(rapidrail_preview) == 5L
)


# 8. Aggregate annual statistics using Spark SQL ------------

# Spark processes the combined dataset internally.
# Only the aggregated annual results are returned to R.

message("Validating annual dataset coverage using Spark...")

rapidrail_annual_summary <- dbGetQuery(
  sc,
  "
  SELECT
    YEAR(date) AS year,
    COUNT(*) AS total_records,
    SUM(ridership) AS total_ridership,
    CAST(MIN(date) AS STRING) AS first_date,
    CAST(MAX(date) AS STRING) AS last_date
  FROM rapidrail_raw
  GROUP BY YEAR(date)
  ORDER BY year
  "
)

print(rapidrail_annual_summary)


# 9. Validate integrity across Arrow and Spark --------------

# Compare annual record counts, ridership sums and date
# coverage to detect inconsistencies during ingestion.

stopifnot(
  nrow(rapidrail_annual_summary) == length(years),
  setequal(rapidrail_annual_summary$year, years)
)

arrow_reference <- arrow_annual_summary[
  match(
    rapidrail_annual_summary$year,
    arrow_annual_summary$year
  ),
]

ingestion_validation <- data.frame(
  year = rapidrail_annual_summary$year,
  
  record_count_matches =
    as.numeric(rapidrail_annual_summary$total_records) ==
    arrow_reference$total_records,
  
  ridership_sum_matches =
    as.numeric(rapidrail_annual_summary$total_ridership) ==
    arrow_reference$total_ridership,
  
  first_date_matches =
    rapidrail_annual_summary$first_date ==
    arrow_reference$first_date,
  
  last_date_matches =
    rapidrail_annual_summary$last_date ==
    arrow_reference$last_date
)

print(ingestion_validation)

stopifnot(
  all(ingestion_validation$record_count_matches),
  all(ingestion_validation$ridership_sum_matches),
  all(ingestion_validation$first_date_matches),
  all(ingestion_validation$last_date_matches)
)

total_raw_records <- sum(
  as.numeric(rapidrail_annual_summary$total_records)
)

message(
  "Total raw ridership records: ",
  format(
    total_raw_records,
    big.mark = ",",
    scientific = FALSE
  )
)


# 10. Export ingestion audit --------------------------------

dir.create(
  "03_outputs/audit",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  list(
    data_source = base_url,
    processing_engine = "Apache Arrow and Apache Spark SQL",
    parquet_version = "1.0",
    compression = "snappy",
    download_summary = rail_download_summary,
    arrow_annual_summary = arrow_annual_summary,
    annual_summary = rapidrail_annual_summary,
    schema = rapidrail_schema,
    ingestion_validation = ingestion_validation,
    total_raw_records = total_raw_records,
    ingestion_sql = ingestion_sql
  ),
  "03_outputs/audit/rapidrail_ingestion_audit.rds"
)

message("All annual ingestion validations passed.")
message("Rapid Rail ingestion completed successfully.")
message("Spark view rapidrail_raw is ready for preprocessing.")