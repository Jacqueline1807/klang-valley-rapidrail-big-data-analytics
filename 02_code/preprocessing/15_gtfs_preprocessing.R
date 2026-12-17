
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 15_gtfs_preprocessing.R
# Purpose: Validate and standardise GTFS reference data
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)
library(readr)


# 1. Load GTFS datasets -------------------------------------

station_reference <- read_csv(
  "01_data/reference/gtfs_stations_2026.csv",
  col_types = cols(
    .default = col_character(),
    stop_lat = col_double(),
    stop_lon = col_double()
  ),
  show_col_types = FALSE
)

rapid_bus <- readRDS(
  "01_data/reference/gtfs_rapid_bus_kl.rds"
)

mrt_feeder <- readRDS(
  "01_data/reference/gtfs_mrt_feeder_bus.rds"
)


# 2. Helper function ----------------------------------------

# Identify missing or empty values.
has_value <- function(x) {
  !is.na(x) & str_trim(x) != ""
}


# 3. Validate GTFS table structures -------------------------

# Each bus feed requires four related tables.
required_tables <- list(
  routes = c("route_id", "route_short_name", "route_long_name"),
  stops = c("stop_id", "stop_name", "stop_lat", "stop_lon"),
  trips = c("trip_id", "route_id"),
  stop_times = c("trip_id", "stop_id")
)

validate_gtfs <- function(feed, feed_name) {
  
  # Confirm that all required tables and columns exist.
  for (table_name in names(required_tables)) {
    
    if (!table_name %in% names(feed)) {
      stop(feed_name, ": missing table ", table_name)
    }
    
    missing_columns <- setdiff(
      required_tables[[table_name]],
      names(feed[[table_name]])
    )
    
    if (length(missing_columns) > 0L) {
      stop(
        feed_name, ": missing columns in ", table_name,
        ": ", paste(missing_columns, collapse = ", ")
      )
    }
    
    stopifnot(nrow(feed[[table_name]]) > 0L)
  }
}

validate_gtfs(rapid_bus, "Rapid Bus KL")
validate_gtfs(mrt_feeder, "MRT Feeder Bus")

# Confirm that the railway reference contains the fields
# required for station matching and spatial analysis.
stopifnot(
  nrow(station_reference) > 0L,
  all(
    c(
      "stop_id", "stop_name", "category",
      "route_id", "stop_lat", "stop_lon"
    ) %in% names(station_reference)
  )
)


# 4. Audit bus GTFS data integrity --------------------------

# Examine primary keys and relationships between routes,
# trips, stops and stop-time records.

audit_gtfs <- function(feed, feed_name) {
  
  tibble(
    dataset = feed_name,
    
    total_routes = nrow(feed$routes),
    total_stops = nrow(feed$stops),
    total_trips = nrow(feed$trips),
    total_stop_times = nrow(feed$stop_times),
    
    # Check duplicate primary identifiers.
    duplicate_route_ids = sum(
      duplicated(feed$routes$route_id)
    ),
    
    duplicate_stop_ids = sum(
      duplicated(feed$stops$stop_id)
    ),
    
    duplicate_trip_ids = sum(
      duplicated(feed$trips$trip_id)
    ),
    
    # Check missing primary identifiers.
    missing_route_ids = sum(!has_value(feed$routes$route_id)),
    missing_stop_ids = sum(!has_value(feed$stops$stop_id)),
    missing_trip_ids = sum(!has_value(feed$trips$trip_id)),
    
    # Check relationships between GTFS tables.
    trips_without_valid_route = sum(
      !has_value(feed$trips$route_id) |
        !feed$trips$route_id %in% feed$routes$route_id
    ),
    
    stop_times_without_valid_trip = sum(
      !has_value(feed$stop_times$trip_id) |
        !feed$stop_times$trip_id %in% feed$trips$trip_id
    ),
    
    stop_times_without_valid_stop = sum(
      !has_value(feed$stop_times$stop_id) |
        !feed$stop_times$stop_id %in% feed$stops$stop_id
    ),
    
    trips_without_stop_times = sum(
      !feed$trips$trip_id %in% feed$stop_times$trip_id
    )
  )
}

# Audit each bus feed separately because their identifiers
# may overlap even when they represent different services.
gtfs_integrity_audit <- bind_rows(
  audit_gtfs(rapid_bus, "Rapid Bus KL"),
  audit_gtfs(mrt_feeder, "MRT Feeder Bus")
)

print(gtfs_integrity_audit, width = Inf)

# Stop if primary identifiers are missing or duplicated.
stopifnot(
  all(gtfs_integrity_audit$duplicate_route_ids == 0L),
  all(gtfs_integrity_audit$duplicate_stop_ids == 0L),
  all(gtfs_integrity_audit$duplicate_trip_ids == 0L),
  all(gtfs_integrity_audit$missing_route_ids == 0L),
  all(gtfs_integrity_audit$missing_stop_ids == 0L),
  all(gtfs_integrity_audit$missing_trip_ids == 0L)
)

# Flag unmatched references for further investigation.
# Do not silently remove them from the source datasets.
if (
  any(gtfs_integrity_audit$trips_without_valid_route > 0L) |
  any(gtfs_integrity_audit$stop_times_without_valid_trip > 0L) |
  any(gtfs_integrity_audit$stop_times_without_valid_stop > 0L)
) {
  warning("Unmatched GTFS references detected. Inspect integrity audit.")
}


# 5. Audit railway station data -----------------------------

rail_station_audit <- station_reference %>%
  summarise(
    total_records = n(),
    unique_station_ids = n_distinct(stop_id),
    duplicate_station_ids = sum(duplicated(stop_id)),
    missing_station_ids = sum(!has_value(stop_id)),
    unique_station_names = n_distinct(stop_name),
    missing_latitude = sum(is.na(stop_lat)),
    missing_longitude = sum(is.na(stop_lon)),
    
    invalid_coordinates = sum(
      abs(stop_lat) > 90 | abs(stop_lon) > 180,
      na.rm = TRUE
    )
  )

print(rail_station_audit, width = Inf)

# Inspect the distribution of stations across rail lines.
rail_route_summary <- station_reference %>%
  count(category, route_id, sort = TRUE)

print(rail_route_summary, n = Inf)

# Repeated station names may represent interchange stations
# serving multiple rail lines, so retain them.
shared_station_names <- station_reference %>%
  count(stop_name, sort = TRUE) %>%
  filter(n > 1L)

print(shared_station_names, n = Inf)

stopifnot(
  rail_station_audit$duplicate_station_ids == 0L,
  rail_station_audit$missing_station_ids == 0L
)


# 6. Standardise bus route codes ----------------------------

# Remove whitespace and convert route codes to uppercase.
normalize_route_code <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace_all("\\s+", "")
}

# Recognise alphanumeric and numerical bus route codes.
# Examples: T450, SA06, 402 and 190B.
valid_route_code_pattern <- paste0(
  "^(?:[A-Z]{1,3}[0-9]{2,4}[A-Z]?|",
  "[0-9]{3}[A-Z]?)$"
)

prepare_route_reference <- function(feed, feed_name) {
  
  feed$routes %>%
    mutate(
      feed_source = feed_name,
      
      short_code = normalize_route_code(route_short_name),
      long_code = normalize_route_code(route_long_name),
      
      # Prefer a valid short route code and use the long
      # route name only when it contains a valid code.
      route_code = case_when(
        str_detect(short_code, valid_route_code_pattern) ~ short_code,
        str_detect(long_code, valid_route_code_pattern) ~ long_code,
        TRUE ~ NA_character_
      ),
      
      # Preserve the source of each standardised code.
      route_code_source = case_when(
        !is.na(route_code) &
          route_code == short_code ~ "route_short_name",
        
        !is.na(route_code) &
          route_code == long_code ~ "route_long_name",
        
        TRUE ~ "No standard route code"
      )
    ) %>%
    select(
      feed_source,
      route_id,
      route_code,
      route_code_source,
      route_short_name,
      route_long_name
    )
}

# Combine route references while preserving feed provenance.
bus_route_reference <- bind_rows(
  prepare_route_reference(rapid_bus, "Rapid Bus KL"),
  prepare_route_reference(mrt_feeder, "MRT Feeder Bus")
)

# Summarise the availability of standardised route codes.
route_reference_audit <- bus_route_reference %>%
  group_by(feed_source) %>%
  summarise(
    total_routes = n(),
    routes_with_code = sum(has_value(route_code)),
    routes_without_code = sum(!has_value(route_code)),
    unique_route_codes = n_distinct(route_code, na.rm = TRUE),
    .groups = "drop"
  )

print(route_reference_audit, width = Inf)

# Preserve routes without recognised codes for later review.
unclassified_routes <- bus_route_reference %>%
  filter(!has_value(route_code))

# Route identifiers must be unique within each feed.
stopifnot(
  nrow(bus_route_reference) ==
    nrow(rapid_bus$routes) + nrow(mrt_feeder$routes),
  
  anyDuplicated(
    bus_route_reference[c("feed_source", "route_id")]
  ) == 0L
)


# 7. Standardise railway station identifiers ----------------

# Harmonise station code formats used by different datasets
# without replacing the original station identifiers.

normalize_station_code <- function(x) {
  x %>%
    str_to_upper() %>%
    str_trim() %>%
    
    # Standardise the Putrajaya Line prefix.
    str_replace("^PYL", "PY") %>%
    
    # Remove leading zeros from station numbers.
    str_replace("^([A-Z]+)0+([0-9])", "\\1\\2") %>%
    
    # Harmonise the Bukit Bintang station identifier.
    str_replace("^KG18A$", "KG18")
}

# Test representative station identifier variations.
stopifnot(
  normalize_station_code("AG01") == "AG1",
  normalize_station_code("KJ09") == "KJ9",
  normalize_station_code("PYL03") == "PY3",
  normalize_station_code("KG18A") == "KG18"
)

# Create the standardised railway station reference.
gtfs_station_standardized <- station_reference %>%
  transmute(
    gtfs_stop_id = stop_id,
    station_key = normalize_station_code(stop_id),
    gtfs_station_name = stop_name,
    gtfs_category = category,
    gtfs_route_id = route_id,
    expected_gtfs_route = route_id,
    rail_lat = as.numeric(stop_lat),
    rail_lon = as.numeric(stop_lon)
  )

# Ensure that normalisation does not create duplicate keys.
stopifnot(
  nrow(gtfs_station_standardized) == nrow(station_reference),
  all(has_value(gtfs_station_standardized$station_key)),
  anyDuplicated(gtfs_station_standardized$station_key) == 0L
)


# 8. Validate geographical coordinates ---------------------

# Identify missing or invalid coordinates without
# automatically replacing or removing them.
invalid_rail_coordinates <- gtfs_station_standardized %>%
  filter(
    !is.finite(rail_lat) |
      !is.finite(rail_lon) |
      abs(rail_lat) > 90 |
      abs(rail_lon) > 180
  )

# Audit bus stop coordinates separately for each feed.
audit_bus_coordinates <- function(feed, feed_name) {
  
  feed$stops %>%
    mutate(
      bus_lat = suppressWarnings(as.numeric(stop_lat)),
      bus_lon = suppressWarnings(as.numeric(stop_lon))
    ) %>%
    summarise(
      dataset = feed_name,
      total_stops = n(),
      
      missing_coordinates = sum(
        is.na(bus_lat) | is.na(bus_lon)
      ),
      
      invalid_coordinates = sum(
        (!is.na(bus_lat) & !is.finite(bus_lat)) |
          (!is.na(bus_lon) & !is.finite(bus_lon)) |
          abs(bus_lat) > 90 |
          abs(bus_lon) > 180,
        na.rm = TRUE
      )
    )
}

bus_coordinate_audit <- bind_rows(
  audit_bus_coordinates(rapid_bus, "Rapid Bus KL"),
  audit_bus_coordinates(mrt_feeder, "MRT Feeder Bus")
)

print(bus_coordinate_audit, width = Inf)

if (
  nrow(invalid_rail_coordinates) > 0L |
  any(bus_coordinate_audit$missing_coordinates > 0L) |
  any(bus_coordinate_audit$invalid_coordinates > 0L)
) {
  warning("Coordinate issues detected. Review before spatial analysis.")
}


# 9. Export standardised reference datasets ----------------

saveRDS(
  bus_route_reference,
  "01_data/reference/gtfs_bus_route_reference.rds"
)

saveRDS(
  gtfs_station_standardized,
  "01_data/reference/gtfs_rail_station_standardized.rds"
)


# 10. Save GTFS preprocessing audit -------------------------

saveRDS(
  list(
    gtfs_integrity = gtfs_integrity_audit,
    rail_station_audit = rail_station_audit,
    rail_route_summary = rail_route_summary,
    shared_station_names = shared_station_names,
    route_reference_audit = route_reference_audit,
    unclassified_routes = unclassified_routes,
    invalid_rail_coordinates = invalid_rail_coordinates,
    bus_coordinate_audit = bus_coordinate_audit
  ),
  "03_outputs/audit/gtfs_preprocessing_audit.rds"
)

message("GTFS preprocessing completed.")
message("Rail station records: ", nrow(gtfs_station_standardized))
message("Bus route records: ", nrow(bus_route_reference))
