
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 03_gtfs_rail_ingestion.R
# Purpose: Acquire Rapid Rail GTFS station information
# ============================================================


# 1. Load required packages ----------------------------------

# readr imports CSV-formatted GTFS text files.
# dplyr provides tools for data inspection and validation.

library(readr)
library(dplyr)


# 2. Define GTFS data source ---------------------------------

# The GTFS Static API provides public transport reference
# information from Prasarana through data.gov.my.

gtfs_url <- paste0(
  "https://api.data.gov.my/gtfs-static/",
  "prasarana?category=rapid-rail-kl"
)

# Create a dedicated directory for the original GTFS files.

raw_gtfs_dir <- file.path(
  "01_data",
  "raw",
  "gtfs",
  "rapid_rail"
)

dir.create(
  raw_gtfs_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define the location of the original ZIP file.

gtfs_zip <- file.path(
  raw_gtfs_dir,
  "rapid_rail_gtfs.zip"
)


# 3. Download GTFS dataset -----------------------------------

# Download the GTFS feed only if a local copy does not exist.
# This preserves the acquired snapshot and avoids retrieving
# a different network version every time the script runs.

if (!file.exists(gtfs_zip)) {
  
  message("Downloading Rapid Rail GTFS dataset...")
  
  # Download to a temporary file first to prevent incomplete
  # downloads from being treated as valid raw datasets.
  
  temp_zip <- paste0(gtfs_zip, ".part")
  
  status <- download.file(
    url = gtfs_url,
    destfile = temp_zip,
    mode = "wb",
    method = "libcurl"
  )
  
  # Verify that the download is successful.
  
  stopifnot(
    status == 0,
    file.size(temp_zip) > 0
  )
  
  # Confirm that the downloaded file contains stops.txt.
  
  stopifnot(
    "stops.txt" %in% unzip(
      temp_zip,
      list = TRUE
    )$Name
  )
  
  # Preserve the successfully downloaded ZIP file.
  
  stopifnot(file.rename(temp_zip, gtfs_zip))
  
} else {
  
  message("Existing Rapid Rail GTFS dataset found.")
  
}


# 4. Inspect GTFS archive ------------------------------------

# List the files contained within the downloaded ZIP archive.
# GTFS feeds may contain several related transport tables.

gtfs_contents <- unzip(
  gtfs_zip,
  list = TRUE
)

print(gtfs_contents)

# Ensure that the required station information is available.

stopifnot(
  "stops.txt" %in% gtfs_contents$Name
)


# 5. Extract station information -----------------------------

# Extract only stops.txt because this dataset is intended
# to provide geographical rail station information.

unzip(
  gtfs_zip,
  files = "stops.txt",
  exdir = raw_gtfs_dir
)

# Define the extracted station file location.

gtfs_stops_path <- file.path(
  raw_gtfs_dir,
  "stops.txt"
)

stopifnot(file.exists(gtfs_stops_path))


# 6. Import station information ------------------------------

# Read the GTFS station table into R.
#
# Preserve station identifiers as character values to avoid
# losing leading zeros or changing identifier formats.
#
# Latitude and longitude are imported as numeric values.

gtfs_stops <- read_csv(
  gtfs_stops_path,
  col_types = cols(
    stop_id = col_character(),
    stop_name = col_character(),
    stop_lat = col_double(),
    stop_lon = col_double(),
    .default = col_character()
  ),
  show_col_types = FALSE
)

# Inspect dataset dimensions and column names.

print(dim(gtfs_stops))
print(names(gtfs_stops))

# Inspect data types and preview station records.

glimpse(gtfs_stops)
print(head(gtfs_stops, 10))


# 7. Validate station information ----------------------------

# Define the essential columns required for spatial analysis.

required_gtfs_columns <- c(
  "stop_id",
  "stop_name",
  "stop_lat",
  "stop_lon"
)

# Ensure that all essential columns are present.

stopifnot(
  nrow(gtfs_stops) > 0,
  all(required_gtfs_columns %in% names(gtfs_stops))
)

# Check missing values in the essential station columns.

print(
  colSums(
    is.na(gtfs_stops[required_gtfs_columns])
  )
)

# Identify records with missing or invalid coordinates.
#
# Valid latitude values range from -90 to 90 degrees.
# Valid longitude values range from -180 to 180 degrees.

invalid_coordinates <- gtfs_stops %>%
  filter(
    is.na(stop_lat) |
      is.na(stop_lon) |
      !between(stop_lat, -90, 90) |
      !between(stop_lon, -180, 180)
  )

# Display the number of records with invalid coordinates.

print(nrow(invalid_coordinates))

# Display invalid records for manual inspection if necessary.
# No station records are automatically deleted.

if (nrow(invalid_coordinates) > 0) {
  
  warning("Invalid station coordinates require review.")
  
  print(invalid_coordinates)
  
}

# Check for repeated station identifiers.
# Repeated identifiers are reported rather than automatically
# removed because they require further investigation.

duplicate_stop_ids <- gtfs_stops %>%
  count(stop_id, name = "frequency") %>%
  filter(frequency > 1)

print(duplicate_stop_ids)


# 8. Export station reference --------------------------------

# Save the station reference separately from the original
# GTFS feed for subsequent station matching and integration.

gtfs_output <- file.path(
  "01_data",
  "reference",
  "gtfs_stations_2026.csv"
)

write_csv(
  gtfs_stops,
  gtfs_output
)

# Verify that the reference file was successfully created.

stopifnot(file.exists(gtfs_output))

message("Rapid Rail GTFS ingestion completed.")
message("Output saved to: ", gtfs_output)
