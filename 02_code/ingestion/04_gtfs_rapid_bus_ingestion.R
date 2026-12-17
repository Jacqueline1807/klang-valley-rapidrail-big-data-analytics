
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 04_gtfs_rapid_bus_ingestion.R
# Purpose: Acquire Rapid Bus KL GTFS reference data
# ============================================================


# 1. Load required package -----------------------------------

# readr imports CSV-formatted GTFS text files into R.

library(readr)


# 2. Define the data source ----------------------------------

# Official Prasarana GTFS Static API for Rapid Bus KL.

bus_url <- paste0(
  "https://api.data.gov.my/gtfs-static/",
  "prasarana?category=rapid-bus-kl"
)

# Create a dedicated folder for the original bus GTFS files.

raw_bus_dir <- file.path(
  "01_data", "raw", "gtfs", "rapid_bus_kl"
)

dir.create(
  raw_bus_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# Define the location of the original ZIP archive.

bus_zip <- file.path(
  raw_bus_dir,
  "rapid_bus_kl_gtfs.zip"
)

# Specify the four GTFS tables required for our analysis.

required_files <- c(
  "routes.txt",
  "stops.txt",
  "trips.txt",
  "stop_times.txt"
)


# 3. Download the GTFS dataset -------------------------------

# Download only when a local ZIP file does not exist.
# This preserves the original acquired network snapshot.

if (!file.exists(bus_zip)) {
  
  message("Downloading Rapid Bus KL GTFS dataset...")
  
  # Use a temporary filename to avoid retaining an
  # incomplete download as the original dataset.
  
  temp_zip <- paste0(bus_zip, ".part")
  
  status <- download.file(
    url = bus_url,
    destfile = temp_zip,
    mode = "wb",
    method = "libcurl"
  )
  
  # Verify the download before preserving the ZIP file.
  
  stopifnot(
    status == 0,
    file.size(temp_zip) > 0
  )
  
  stopifnot(
    all(
      required_files %in%
        basename(unzip(temp_zip, list = TRUE)$Name)
    )
  )
  
  stopifnot(file.rename(temp_zip, bus_zip))
  
} else {
  
  message("Existing Rapid Bus KL GTFS dataset found.")
  
}


# 4. Inspect and extract the required files -----------------

# Inspect the original ZIP archive.

bus_contents <- unzip(
  bus_zip,
  list = TRUE
)

print(bus_contents)

# Locate the required tables, including files that may
# be stored inside subdirectories within the archive.

required_entries <- bus_contents$Name[
  basename(bus_contents$Name) %in% required_files
]

# Ensure that exactly one copy of each required table exists.

stopifnot(
  length(required_entries) == length(required_files),
  setequal(basename(required_entries), required_files)
)

# Arrange the archive entries in the required table order.

required_entries <- required_entries[
  match(required_files, basename(required_entries))
]

# Extract only the four tables required for the project.

unzip(
  bus_zip,
  files = required_entries,
  exdir = raw_bus_dir
)

# Define the extracted file paths.

bus_paths <- file.path(
  raw_bus_dir,
  required_entries
)

stopifnot(all(file.exists(bus_paths)))


# 5. Import the GTFS tables ----------------------------------

# Import each table separately using lapply().
#
# All columns are initially imported as character values,
# consistent with the original methodology.
#
# This preserves route IDs, stop IDs, leading zeros and
# GTFS time values without unintended type conversion.

rapid_bus <- lapply(
  bus_paths,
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

# Assign meaningful names to each table within the list.

names(rapid_bus) <- c(
  "routes",
  "stops",
  "trips",
  "stop_times"
)


# 6. Inspect the imported datasets ---------------------------

# Display the dimensions of each GTFS table.

print(lapply(rapid_bus, dim))

# Display the column names of each table.

print(lapply(rapid_bus, names))

# Preview the first five records from each table.

print(lapply(rapid_bus, head, 5))


# 7. Validate the dataset structure --------------------------

# Define the essential columns required for subsequent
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

# Check that each table contains records and all its
# required columns before exporting the reference dataset.

for (table_name in names(required_columns)) {
  
  stopifnot(
    nrow(rapid_bus[[table_name]]) > 0,
    
    all(
      required_columns[[table_name]] %in%
        names(rapid_bus[[table_name]])
    )
  )
  
}


# 8. Summarise the imported tables ---------------------------

# Record the dimensions of each table for data auditing.

bus_ingestion_summary <- data.frame(
  table = names(rapid_bus),
  
  rows = sapply(rapid_bus, nrow),
  
  columns = sapply(rapid_bus, ncol),
  
  row.names = NULL
)

print(bus_ingestion_summary)


# 9. Save the bus GTFS reference -----------------------------

# Store the four related tables together in an RDS file.
# RDS preserves the named list and original data types.

bus_output <- file.path(
  "01_data",
  "reference",
  "gtfs_rapid_bus_kl.rds"
)

saveRDS(
  rapid_bus,
  bus_output
)

# Verify that the reference file was created.

stopifnot(file.exists(bus_output))

message("Rapid Bus KL GTFS ingestion completed.")
message("Output saved to: ", bus_output)
