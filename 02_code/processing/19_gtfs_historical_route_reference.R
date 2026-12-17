
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 19_gtfs_historical_route_reference.R
# Purpose: Recover documented historical bus-rail connections
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)
library(arrow)


# 1. Load reference datasets --------------------------------

reported_route_validation <- readRDS(
  "01_data/reference/gtfs_bus_route_validation.rds"
)

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

daily_origin <- read_parquet(
  "01_data/processed/rapidrail_daily_origin_2023_2026.parquet",
  col_select = "origin"
)

# Extract station identifiers from the ridership dataset.
ridership_station_reference <- daily_origin %>%
  distinct(origin) %>%
  mutate(
    station_code = str_extract(origin, "^[^:]+"),
    station_name = str_trim(str_remove(origin, "^[^:]+:")),
    station_prefix = str_extract(station_code, "^[A-Z]+")
  ) %>%
  arrange(station_code)

stopifnot(
  !anyNA(ridership_station_reference$station_code),
  anyDuplicated(ridership_station_reference$station_code) == 0L,
  anyDuplicated(reported_route_validation$route_code) == 0L
)


# 2. Construct historical bus route reference --------------

# Record documented connections from transport references
# and manually reviewed Rapid KL announcements.
# An unknown station connection is retained as NA.

historical_bus_reference <- tribble(
  ~route_code, ~station_code, ~evidence_source,
  
  "191", "MR10", "Rapid KL announcement - Record 6",
  
  "402", "AG13", "Published route reference",
  "402", "KG22", "Published route reference",
  "402", "AG03", "Published route reference",
  "402", "MR11", "Published route reference",
  "402", "PYL17", "Published route reference",
  "402", "KJ10", "Published route reference",
  
  "T111", "PYL08", "MRT Corp",
  "T454", "KG31", "Feeder route reference",
  "T542", "PYL36", "MRT Corp",
  "T562", "PYL31", "MRT Corp",
  
  "T563", "PYL31", "MRT Corp",
  "T563", "SP17", "Feeder route reference",
  "T563", "SP18", "Feeder route reference",
  
  "T820", "KG14", "Feeder route reference",
  
  "SA06", NA_character_, "Selangor State Assembly"
)


# 3. Attach supporting evidence sources --------------------

# Preserve source URLs to ensure that manually documented
# connections remain traceable.

historical_bus_reference <- historical_bus_reference %>%
  mutate(
    source_url = case_when(
      
      route_code == "191" ~ NA_character_,
      
      route_code == "402" ~
        "https://busmaps.com/en/malaysia/public_transit-line-402-3292514123-1135099588",
      
      route_code == "T454" ~
        "https://mrt.com.my/feeder_bus/t454.htm",
      
      route_code == "T820" ~
        "https://mrt.com.my/feeder_bus/t820.htm",
      
      route_code == "T563" &
        station_code %in% c("SP17", "SP18") ~
        "https://mrt.com.my/feeder_bus/t563.htm",
      
      route_code == "SA06" ~
        "https://dewan.selangor.gov.my/question/kesinambungan-kepada-sistem-pengangkutan-awam/",
      
      TRUE ~
        "https://www.mymrt.com.my/projects/putrajaya-line/feeder-bus/"
    ),
    
    connectivity_status = case_when(
      is.na(station_code) ~ "Rapid Rail connection unresolved",
      route_code == "191" ~ "Explicit historical announcement connection",
      TRUE ~ "Documented route connectivity"
    )
  )

# Recover the Facebook announcement URL for route 191.
source_191 <- event_classified %>%
  filter(record_id == 6L) %>%
  pull(analysis_url_single) %>%
  unique()

if (length(source_191) == 1L) {
  historical_bus_reference$source_url[
    historical_bus_reference$route_code == "191"
  ] <- source_191
}


# 4. Validate historical railway station connections -------

# Match documented station codes against actual stations
# appearing in the ridership dataset.

historical_bus_reference <- historical_bus_reference %>%
  left_join(
    ridership_station_reference %>%
      select(station_code, station_name, origin),
    by = "station_code",
    na_matches = "never"
  ) %>%
  mutate(
    station_validation = case_when(
      is.na(station_code) ~ "Unresolved connectivity",
      !is.na(origin) ~ "Matched ridership station",
      TRUE ~ "Station code not found"
    )
  )

historical_station_summary <- historical_bus_reference %>%
  count(station_validation, sort = TRUE)

print(historical_station_summary, width = Inf)

# Preserve connections that could not be resolved.
unresolved_historical_connections <- historical_bus_reference %>%
  filter(station_validation != "Matched ridership station")

print(unresolved_historical_connections, n = Inf)


# 5. Extend reported route validation ----------------------

# Count documented railway station connections per route.
historical_connectivity_summary <- historical_bus_reference %>%
  group_by(route_code) %>%
  summarise(
    documented_station_connections = sum(
      station_validation == "Matched ridership station"
    ),
    .groups = "drop"
  )

# Combine current GTFS validation with historical evidence.
# Current GTFS matches and documented historical
# connections remain distinguishable.

route_validation_extended <- reported_route_validation %>%
  left_join(historical_connectivity_summary, by = "route_code") %>%
  mutate(
    documented_station_connections = coalesce(
      documented_station_connections, 0L
    ),
    
    route_reference_status = case_when(
      matching_routes == 1L ~ "Current GTFS match",
      
      matching_routes > 1L ~ "Multiple current GTFS matches",
      
      documented_station_connections > 0L ~
        "Historical connectivity recovered",
      
      route_code == "SA06" ~
        "Documented route - connectivity unresolved",
      
      TRUE ~ "Unresolved route"
    )
  )

extended_route_summary <- route_validation_extended %>%
  group_by(route_reference_status) %>%
  summarise(
    unique_route_codes = n(),
    route_day_mentions = sum(announcement_days),
    .groups = "drop"
  )

print(extended_route_summary, width = Inf)


# 6. Validate reference integrity ---------------------------

stopifnot(
  n_distinct(historical_bus_reference$route_code) == 9L,
  
  anyDuplicated(
    historical_bus_reference[c("route_code", "station_code")]
  ) == 0L,
  
  nrow(route_validation_extended) ==
    nrow(reported_route_validation),
  
  anyDuplicated(route_validation_extended$route_code) == 0L,
  
  sum(route_validation_extended$announcement_days) ==
    sum(reported_route_validation$announcement_days)
)

# Identify changes in current GTFS coverage.
# Historical routes may reappear in newly published feeds.
unmatched_route_codes <- reported_route_validation %>%
  filter(matching_routes == 0L) %>%
  pull(route_code)

if (!setequal(
  historical_bus_reference$route_code,
  unmatched_route_codes
)) {
  warning(
    "Historical route codes differ from current unmatched routes. ",
    "Review the GTFS snapshot."
  )
}


# 7. Export reference datasets and audit --------------------

saveRDS(
  ridership_station_reference,
  "01_data/reference/rapidrail_station_reference.rds"
)

saveRDS(
  historical_bus_reference,
  "01_data/reference/gtfs_historical_bus_reference.rds"
)

saveRDS(
  route_validation_extended,
  "01_data/reference/gtfs_bus_route_validation_extended.rds"
)

saveRDS(
  list(
    historical_station_summary = historical_station_summary,
    historical_connectivity_summary = historical_connectivity_summary,
    unresolved_connections = unresolved_historical_connections,
    extended_route_summary = extended_route_summary,
    unmatched_route_codes = unmatched_route_codes
  ),
  "03_outputs/audit/gtfs_historical_route_audit.rds"
)

message("Historical route reference completed.")
message(
  "Historical route codes: ",
  n_distinct(historical_bus_reference$route_code)
)
message(
  "Documented station connections: ",
  sum(
    historical_bus_reference$station_validation ==
      "Matched ridership station"
  )
)