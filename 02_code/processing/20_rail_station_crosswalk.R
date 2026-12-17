
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 20_rail_station_crosswalk.R
# Purpose: Reconcile ridership and GTFS railway stations
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)


# 1. Load station reference datasets ------------------------

ridership_station_reference <- readRDS(
  "01_data/reference/rapidrail_station_reference.rds"
)

gtfs_station_standardized <- readRDS(
  "01_data/reference/gtfs_rail_station_standardized.rds"
)


# 2. Standardise ridership station identifiers --------------

# Harmonise differences in station code formatting.
normalize_station_code <- function(x) {
  x %>%
    str_to_upper() %>%
    str_trim() %>%
    str_replace("^PYL", "PY") %>%
    str_replace("^([A-Z]+)0+([0-9])", "\\1\\2") %>%
    str_replace("^KG18A$", "KG18")
}

# Remove punctuation, spaces and capitalisation differences
# when comparing station names.
normalize_station_name <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace_all("[^A-Z0-9]", "")
}

# Harmonise station identifiers and GTFS route labels.
ridership_station_standardized <- ridership_station_reference %>%
  mutate(
    station_key = normalize_station_code(station_code),
    
    expected_gtfs_route = case_when(
      station_prefix == "KG" ~ "MRT",
      station_prefix == "SP" ~ "PH",
      TRUE ~ station_prefix
    )
  )

stopifnot(
  nrow(ridership_station_standardized) > 0L,
  !anyNA(ridership_station_standardized$station_key),
  anyDuplicated(ridership_station_standardized$station_key) == 0L,
  anyDuplicated(gtfs_station_standardized$station_key) == 0L
)


# 3. Define documented station name aliases -----------------

# Preserve verified naming differences caused by spelling
# variations, abbreviations and station sponsorship names.

station_name_aliases <- tribble(
  ~station_code, ~expected_gtfs_name,
  
  "AG06", "BANDARAYA - UOB",
  "KG10", "TAMAN TUN DR ISMAIL",
  "KG29", "BANDAR TUN HUSSEIN ONN",
  "KJ11", "KAMPUNG BARU - CBP COOPBANK PERTAMA",
  "KJ15", "KL SENTRAL - REDONE",
  "KJ16", "BANGSAR - BANK RAKYAT",
  "KJ27", "GLENMARIE",
  "SP22", "KINRARA BK5",
  "SA15", "SEKSYEN 7 - PETWORLD"
)


# 4. Construct railway station crosswalk --------------------

# Match station codes together with their expected rail lines.
# Validate names using normalised names and documented aliases.

rail_station_crosswalk_refined <- ridership_station_standardized %>%
  left_join(
    gtfs_station_standardized,
    by = c("station_key", "expected_gtfs_route"),
    na_matches = "never"
  ) %>%
  left_join(station_name_aliases, by = "station_code") %>%
  mutate(
    id_match = !is.na(gtfs_stop_id),
    
    name_match =
      normalize_station_name(station_name) ==
      normalize_station_name(gtfs_station_name),
    
    alias_match =
      !is.na(expected_gtfs_name) &
      normalize_station_name(expected_gtfs_name) ==
      normalize_station_name(gtfs_station_name),
    
    match_status = case_when(
      !id_match ~ "Unmatched station identifier",
      name_match ~ "Matched ID and station name",
      alias_match ~ "Matched ID and documented alias",
      TRUE ~ "Unresolved station name discrepancy"
    )
  )

accepted_match_status <- c(
  "Matched ID and station name",
  "Matched ID and documented alias"
)

# Summarise matching results by railway line.
rail_crosswalk_summary <- rail_station_crosswalk_refined %>%
  count(station_prefix, match_status)

print(rail_crosswalk_summary, n = Inf)


# 5. Audit and validate direct station matches ---------------

station_crosswalk_audit <- rail_station_crosswalk_refined %>%
  summarise(
    total_stations = n(),
    unique_ridership_ids = n_distinct(origin),
    unique_gtfs_ids = n_distinct(gtfs_stop_id, na.rm = TRUE),
    matched_stations = sum(id_match),
    accepted_name_matches = sum(match_status %in% accepted_match_status),
    unmatched_stations = sum(!id_match),
    missing_coordinates = sum(is.na(rail_lat) | is.na(rail_lon)),
    matching_coverage = round(mean(id_match) * 100, 2)
  )

print(station_crosswalk_audit, width = Inf)

# Preserve unmatched stations and unresolved name differences.
unresolved_station_matches <- rail_station_crosswalk_refined %>%
  filter(!match_status %in% accepted_match_status)

# Identify GTFS stations not directly represented by
# a separate ridership station identifier.
gtfs_stations_not_in_ridership <- gtfs_station_standardized %>%
  anti_join(
    rail_station_crosswalk_refined %>% filter(id_match),
    by = "gtfs_stop_id"
  )

print(unresolved_station_matches, n = Inf)
print(gtfs_stations_not_in_ridership, n = Inf)

# Save preliminary audit before enforcing validation.
audit_path <- "03_outputs/audit/gtfs_rail_station_reconciliation_audit.rds"

saveRDS(
  list(
    station_audit = station_crosswalk_audit,
    matching_summary = rail_crosswalk_summary,
    name_aliases = station_name_aliases,
    unresolved_matches = unresolved_station_matches,
    unmatched_gtfs = gtfs_stations_not_in_ridership
  ),
  audit_path
)

# Require an accepted match and valid coordinates for
# every ridership station before spatial processing.
stopifnot(
  nrow(rail_station_crosswalk_refined) ==
    nrow(ridership_station_reference),
  
  anyDuplicated(rail_station_crosswalk_refined$origin) == 0L,
  anyDuplicated(rail_station_crosswalk_refined$gtfs_stop_id) == 0L,
  
  all(rail_station_crosswalk_refined$id_match),
  all(rail_station_crosswalk_refined$match_status %in% accepted_match_status),
  
  all(is.finite(rail_station_crosswalk_refined$rail_lat)),
  all(is.finite(rail_station_crosswalk_refined$rail_lon)),
  all(abs(rail_station_crosswalk_refined$rail_lat) <= 90),
  all(abs(rail_station_crosswalk_refined$rail_lon) <= 180)
)


# 6. Construct shared railway station mappings --------------

# Some stations serve multiple rail lines but are represented
# by a single station identifier in the ridership dataset.
# Preserve these additional network relationships.

shared_station_reference <- tribble(
  ~gtfs_stop_id, ~station_code,
  
  # Sri Petaling and Ampang shared stations.
  "SP1",  "AG01",
  "SP2",  "AG02",
  "SP3",  "AG03",
  "SP4",  "AG04",
  "SP5",  "AG05",
  "SP6",  "AG06",
  "SP7",  "AG07",
  "SP8",  "AG08",
  "SP9",  "AG09",
  "SP10", "AG10",
  "SP11", "AG11",
  
  # Putrajaya and Kajang shared stations.
  "PY01", "KG04",
  "PY23", "KG20",
  
  # Kelana Jaya and Sri Petaling shared station.
  "KJ37", "SP31"
)

# Attach GTFS information and corresponding ridership IDs.
shared_station_mapping <- shared_station_reference %>%
  left_join(
    gtfs_station_standardized %>%
      select(
        gtfs_stop_id, gtfs_station_name,
        gtfs_route_id, rail_lat, rail_lon
      ),
    by = "gtfs_stop_id"
  ) %>%
  left_join(
    rail_station_crosswalk_refined %>%
      select(
        station_code, origin, station_name,
        target_gtfs_name = gtfs_station_name
      ),
    by = "station_code"
  ) %>%
  mutate(
    name_verified =
      normalize_station_name(gtfs_station_name) ==
      normalize_station_name(target_gtfs_name)
  )

print(shared_station_mapping, n = Inf, width = Inf)

stopifnot(
  nrow(shared_station_mapping) == 14L,
  !anyNA(shared_station_mapping$origin),
  !anyNA(shared_station_mapping$gtfs_station_name),
  all(shared_station_mapping$name_verified)
)


# 7. Construct complete railway network reference -----------

# Combine direct and shared mappings while preserving
# the original ridership station identifiers.

network_columns <- c(
  "station_code", "origin", "gtfs_stop_id",
  "gtfs_station_name", "gtfs_route_id",
  "rail_lat", "rail_lon"
)

rail_network_reference <- bind_rows(
  
  rail_station_crosswalk_refined %>%
    select(all_of(network_columns)) %>%
    mutate(mapping_type = "Direct station mapping"),
  
  shared_station_mapping %>%
    select(all_of(network_columns)) %>%
    mutate(mapping_type = "Shared station mapping")
)

rail_network_audit <- rail_network_reference %>%
  summarise(
    network_records = n(),
    unique_ridership_stations = n_distinct(origin),
    unique_gtfs_stations = n_distinct(gtfs_stop_id),
    missing_coordinates = sum(is.na(rail_lat) | is.na(rail_lon))
  )

network_line_summary <- rail_network_reference %>%
  count(gtfs_route_id, mapping_type)

print(rail_network_audit, width = Inf)
print(network_line_summary, n = Inf)

# Confirm network expansion does not introduce new
# ridership station identifiers.
stopifnot(
  nrow(rail_network_reference) ==
    nrow(rail_station_crosswalk_refined) +
    nrow(shared_station_mapping),
  
  setequal(
    rail_network_reference$origin,
    ridership_station_reference$origin
  ),
  
  anyDuplicated(rail_network_reference$gtfs_stop_id) == 0L,
  
  all(is.finite(rail_network_reference$rail_lat)),
  all(is.finite(rail_network_reference$rail_lon)),
  all(abs(rail_network_reference$rail_lat) <= 90),
  all(abs(rail_network_reference$rail_lon) <= 180)
)

if (
  nrow(rail_station_crosswalk_refined) != 166L |
  nrow(rail_network_reference) != 180L
) {
  warning("Railway reference dimensions differ from expected counts.")
}


# 8. Export railway reference datasets and audit ------------

saveRDS(
  rail_station_crosswalk_refined,
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

saveRDS(
  shared_station_mapping,
  "01_data/reference/gtfs_shared_station_mapping.rds"
)

saveRDS(
  rail_network_reference,
  "01_data/reference/gtfs_rail_network_reference.rds"
)

saveRDS(
  list(
    station_audit = station_crosswalk_audit,
    matching_summary = rail_crosswalk_summary,
    name_aliases = station_name_aliases,
    unresolved_matches = unresolved_station_matches,
    unmatched_gtfs = gtfs_stations_not_in_ridership,
    shared_station_mapping = shared_station_mapping,
    network_audit = rail_network_audit,
    network_line_summary = network_line_summary
  ),
  audit_path
)

message("Railway station crosswalk completed.")
message("Direct station mappings: ", nrow(rail_station_crosswalk_refined))
message("Shared station mappings: ", nrow(shared_station_mapping))
message("Rail network records: ", nrow(rail_network_reference))
