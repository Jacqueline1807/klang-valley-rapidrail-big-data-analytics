
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 05_gtfs_mrt_feeder_ingestion.R
# Purpose: Acquire MRT Feeder Bus GTFS reference data
# ============================================================


# 1. Load required package -----------------------------------

# readr imports CSV-formatted GTFS text files into R.

library(readr)


# 2. Define the data source ----------------------------------

# Official Prasarana GTFS Static API for MRT Feeder Bus.

feeder_url <- paste0(
  "https://api.data.gov.my/gtfs-static/",
  "prasarana?category=rapid-bus-mrtfeeder"
)

# Create a dedicated folder for the original GTFS files.
# Keep MRT Feeder Bus separate from Rapid Bus KL to avoid
# mixing route identifiers from different transport feeds.

raw_feeder_dir <- file.path(
  "01_data", "raw", "gtfs", "mrt_feeder"
)

dir.create(
  raw_feeder_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define the location of the original ZIP archive.

feeder_zip <- file.path(
  raw_feeder_dir,
  "mrt_feeder_gtfs.zip"
)

# Specify the four GTFS tables required for analysis.

required_files <- c(
  "routes.txt",
  "stops.txt",
  "trips.txt",
  "stop_times.txt"
)


# 3. Download the GTFS dataset -------------------------------

# Download only if a local copy does not already exist.
# This preserves the acquired GTFS network snapshot.

if (!file.exists(feeder_zip)) {
  
  message("Downloading MRT Feeder Bus GTFS dataset...")
  
  # Download to a temporary file to prevent incomplete
  # downloads from being treated as valid datasets.
  
  temp_zip <- paste0(feeder_zip, ".part")
  
  status <- download.file(
    url = feeder_url,
    destfile = temp_zip,
    mode = "wb",
    method = "libcurl"
  )
  
  # Verify that the download was successful.
  
  stopifnot(
    status == 0,
    file.size(temp_zip) > 0
  )
  
  # Confirm that all required GTFS tables are available.
  
  stopifnot(
    all(
      required_files %in%
        basename(unzip(temp_zip, list = TRUE)$Name)
    )
  )
  
  # Preserve the successfully downloaded ZIP archive.
  
  stopifnot(file.rename(temp_zip, feeder_zip))
  
} else {
  
  message("Existing MRT Feeder Bus GTFS dataset found.")
  
}


# 4. Inspect and extract the required files -----------------

# Inspect the contents of the downloaded archive.

feeder_contents <- unzip(
  feeder_zip,
  list = TRUE
)

print(feeder_contents)

# Locate the four required tables, including files stored
# inside subdirectories within the ZIP archive.

required_entries <- feeder_contents$Name[
  basename(feeder_contents$Name) %in% required_files
]

# Ensure that exactly one copy of each required table exists.

stopifnot(
  length(required_entries) == length(required_files),
  setequal(basename(required_entries), required_files)
)

# Arrange the files in the expected table order.

required_entries <- required_entries[
  match(required_files, basename(required_entries))
]

# Extract the required GTFS tables.

unzip(
  feeder_zip,
  files = required_entries,
  exdir = raw_feeder_dir
)

# Define the extracted file paths.

feeder_paths <- file.path(
  raw_feeder_dir,
  required_entries
)

stopifnot(all(file.exists(feeder_paths)))


# 5. Import the GTFS tables ----------------------------------

# Import all four tables separately.
#
# All columns are initially stored as character values
# to preserve original identifiers and GTFS time formats.
#
# Numeric fields such as coordinates will be converted
# during the subsequent preprocessing stage.

mrt_feeder <- lapply(
  feeder_paths,
  function(path) {
    
    read_csv(
      path,
      col_types = cols(
        .default = col_character()
      ),
      show_col_types = FALSE
    )
    
  }
)

# Assign meaningful names to the imported tables.

names(mrt_feeder) <- c(
  "routes",
  "stops",
  "trips",
  "stop_times"
)


# 6. Inspect the imported datasets ---------------------------

# Display the dimensions of each GTFS table.

print(lapply(mrt_feeder, dim))

# Display the column names of each table.

print(lapply(mrt_feeder, names))

# Preview the first five records from each table.

print(lapply(mrt_feeder, head, 5))


# 7. Validate the dataset structure --------------------------

# Define the essential columns needed for subsequent
# route, trip, stop and geographical analysis.

required_columns <- list(
  routes = c(
    "route_id"
  ),
  
  stops = c(
    "stop_id",
    "stop_name",
    "stop_lat",
    "stop_lon"
  ),
  
  trips = c(
    "route_id",
    "trip_id"
  ),
  
  stop_times = c(
    "trip_id",
    "stop_id",
    "stop_sequence"
  )
)

# Verify that each table is not empty and contains
# all required columns before exporting the dataset.

for (table_name in names(required_columns)) {
  
  stopifnot(
    nrow(mrt_feeder[[table_name]]) > 0,
    
    all(
      required_columns[[table_name]] %in%
        names(mrt_feeder[[table_name]])
    )
  )
  
}


# 8. Summarise the imported tables ---------------------------

# Record the number of rows and columns in each table
# for data quality inspection.

feeder_ingestion_summary <- data.frame(
  table = names(mrt_feeder),
  
  rows = sapply(mrt_feeder, nrow),
  
  columns = sapply(mrt_feeder, ncol),
  
  row.names = NULL
)

print(feeder_ingestion_summary)


# 9. Save the MRT Feeder Bus reference -----------------------

# Store all four related tables in one RDS file.
# RDS preserves the named list and original data types.

feeder_output <- file.path(
  "01_data",
  "reference",
  "gtfs_mrt_feeder_bus.rds"
)

saveRDS(
  mrt_feeder,
  feeder_output
)

# Verify that the output file exists.

stopifnot(file.exists(feeder_output))

message("MRT Feeder Bus GTFS ingestion completed.")
message("Output saved to: ", feeder_output)
