
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 18_gtfs_route_stop_mapping.R
# Purpose: Map bus routes to stops using Apache Spark SQL
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(sparklyr)
library(DBI)
library(dplyr)
library(stringr)
library(tidyr)


# 1. Load datasets and verify Spark connection --------------

stopifnot(
  exists("sc"),
  spark_connection_is_open(sc)
)

rapid_bus <- readRDS(
  "01_data/reference/gtfs_rapid_bus_kl.rds"
)

mrt_feeder <- readRDS(
  "01_data/reference/gtfs_mrt_feeder_bus.rds"
)

bus_route_reference <- readRDS(
  "01_data/reference/gtfs_bus_route_reference.rds"
)

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

stopifnot(
  nrow(bus_route_reference) > 0L,
  nrow(event_classified) > 0L,
  anyDuplicated(
    bus_route_reference[c("feed_source", "route_id")]
  ) == 0L
)


# 2. Prepare and register GTFS tables -----------------------

# Combine equivalent tables while preserving feed identity.
# This prevents overlapping identifiers from different feeds
# from being incorrectly matched.

combine_feeds <- function(table_name) {
  bind_rows(
    "Rapid Bus KL" = rapid_bus[[table_name]],
    "MRT Feeder Bus" = mrt_feeder[[table_name]],
    .id = "feed_source"
  )
}

# Retain only fields required for route-stop mapping.
gtfs_tables <- list(
  
  bus_stop_times = combine_feeds("stop_times") %>%
    select(feed_source, trip_id, stop_id),
  
  bus_trips = combine_feeds("trips") %>%
    select(feed_source, trip_id, route_id),
  
  bus_stops = combine_feeds("stops") %>%
    transmute(
      feed_source,
      stop_id,
      bus_stop_name = stop_name,
      bus_lat = suppressWarnings(as.numeric(stop_lat)),
      bus_lon = suppressWarnings(as.numeric(stop_lon))
    ),
  
  bus_routes = bus_route_reference %>%
    select(feed_source, route_id, route_code, route_long_name)
)

# Validate primary identifiers before relational joins.
stopifnot(
  !anyNA(gtfs_tables$bus_trips[c("feed_source", "trip_id")]),
  !anyNA(gtfs_tables$bus_stops[c("feed_source", "stop_id")]),
  
  anyDuplicated(
    gtfs_tables$bus_trips[c("feed_source", "trip_id")]
  ) == 0L,
  
  anyDuplicated(
    gtfs_tables$bus_stops[c("feed_source", "stop_id")]
  ) == 0L
)

# Register tables in Spark without eagerly caching them.
for (table_name in names(gtfs_tables)) {
  sdf_copy_to(
    sc,
    gtfs_tables[[table_name]],
    name = table_name,
    overwrite = TRUE,
    memory = FALSE
  )
}


# 3. Perform distributed route-stop mapping -----------------

# MapReduce-style processing:
# MAP: Associate scheduled trips with their route identifiers.
# SHUFFLE: Group identical trip-stop and route-stop keys.
# REDUCE: Consolidate repeated relationships using DISTINCT.
#
# Include feed_source in every join to prevent cross-feed
# identifier collisions.

mapping_query <- "
WITH unique_trip_stops AS (
    SELECT DISTINCT feed_source, trip_id, stop_id
    FROM bus_stop_times
),

unique_route_stops AS (
    SELECT DISTINCT
        t.feed_source,
        t.route_id,
        st.stop_id

    FROM unique_trip_stops st

    INNER JOIN bus_trips t
        ON st.feed_source = t.feed_source
        AND st.trip_id = t.trip_id
)

SELECT
    rs.route_id,
    rs.stop_id,
    s.bus_stop_name,
    s.bus_lat,
    s.bus_lon,
    rs.feed_source,
    r.route_code,
    r.route_long_name

FROM unique_route_stops rs

INNER JOIN bus_stops s
    ON rs.feed_source = s.feed_source
    AND rs.stop_id = s.stop_id

LEFT JOIN bus_routes r
    ON rs.feed_source = r.feed_source
    AND rs.route_id = r.route_id
"

# Collect only the reduced route-stop relationships.
bus_route_stops <- dbGetQuery(sc, mapping_query) %>%
  as_tibble() %>%
  arrange(feed_source, route_id, stop_id)


# 4. Record Spark execution plan ----------------------------

# Document Spark's physical execution plan, including
# aggregation, exchange and join operators.
spark_execution_plan <- dbGetQuery(
  sc,
  paste("EXPLAIN FORMATTED", mapping_query)
)

print(spark_execution_plan)

writeLines(
  as.character(spark_execution_plan[[1]]),
  "03_outputs/logs/gtfs_route_stop_execution_plan.txt"
)


# 5. Validate reported bus route codes ----------------------

# Expand route mentions into unique post-date-route records.
reported_bus_routes <- event_classified %>%
  select(representative_post_id, event_date, mentioned_bus_routes) %>%
  unnest_longer(mentioned_bus_routes, values_to = "route_code") %>%
  mutate(
    route_code = str_to_upper(route_code),
    route_code = str_remove_all(route_code, "\\s+")
  ) %>%
  filter(!is.na(route_code), route_code != "") %>%
  distinct()

# Count matching GTFS records for each public route code.
route_lookup <- bus_route_reference %>%
  filter(!is.na(route_code)) %>%
  group_by(route_code) %>%
  summarise(
    matching_routes = n(),
    matching_feeds = n_distinct(feed_source),
    feed_sources = paste(sort(unique(feed_source)), collapse = "; "),
    .groups = "drop"
  )

# Distinguish unique, multiple and missing GTFS matches.
reported_route_validation <- reported_bus_routes %>%
  count(route_code, name = "announcement_days") %>%
  left_join(route_lookup, by = "route_code") %>%
  mutate(
    matching_routes = coalesce(matching_routes, 0L),
    matching_feeds = coalesce(matching_feeds, 0L),
    
    validation_status = case_when(
      matching_routes == 0L ~ "Not found in current GTFS",
      matching_routes == 1L ~ "Unique GTFS match",
      TRUE ~ "Multiple GTFS matches"
    )
  )

route_validation_summary <- reported_route_validation %>%
  group_by(validation_status) %>%
  summarise(
    unique_route_codes = n(),
    route_day_mentions = sum(announcement_days),
    .groups = "drop"
  )

print(route_validation_summary, width = Inf)


# 6. Prepare historical route evidence ----------------------

# Routes missing from the current GTFS snapshot may have
# operated during an earlier part of the study period.
unresolved_routes <- reported_route_validation %>%
  filter(matching_routes != 1L)

unmatched_route_codes <- reported_route_validation %>%
  filter(matching_routes == 0L) %>%
  pull(route_code)

historical_route_review <- reported_bus_routes %>%
  filter(route_code %in% unmatched_route_codes) %>%
  left_join(
    event_classified %>%
      select(
        representative_post_id, event_date, record_id,
        verification_tier, transport_mode_candidate,
        analysis_text
      ),
    by = c("representative_post_id", "event_date")
  ) %>%
  arrange(route_code, event_date)


# 7. Validate and summarise mapping results -----------------

# Evaluate route-stop coverage and coordinate quality.
route_stop_audit <- bus_route_stops %>%
  group_by(feed_source) %>%
  summarise(
    route_stop_pairs = n(),
    unique_routes = n_distinct(route_id),
    unique_stops = n_distinct(stop_id),
    missing_coordinates = sum(is.na(bus_lat) | is.na(bus_lon)),
    
    invalid_coordinates = sum(
      abs(bus_lat) > 90 | abs(bus_lon) > 180,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

# Preserve unresolved geographical and relational evidence.
invalid_bus_coordinates <- bus_route_stops %>%
  filter(
    !is.finite(bus_lat) | !is.finite(bus_lon) |
      abs(bus_lat) > 90 | abs(bus_lon) > 180
  )

routes_without_mapped_stops <- bus_route_reference %>%
  anti_join(bus_route_stops, by = c("feed_source", "route_id"))

unmatched_route_stop_pairs <- bus_route_stops %>%
  anti_join(bus_route_reference, by = c("feed_source", "route_id"))

# Measure the reduction from scheduled stop visits to
# unique route-stop relationships.
gtfs_processing_summary <- gtfs_tables$bus_stop_times %>%
  count(feed_source, name = "original_stop_time_records") %>%
  left_join(route_stop_audit, by = "feed_source") %>%
  mutate(
    reduction_percentage = round(
      100 * (1 - route_stop_pairs / original_stop_time_records), 2
    )
  )

route_mention_summary <- tibble(
  unique_reported_routes = nrow(reported_route_validation),
  route_day_mentions = nrow(reported_bus_routes),
  unique_gtfs_matches = sum(reported_route_validation$matching_routes == 1L),
  unmatched_routes = sum(reported_route_validation$matching_routes == 0L),
  multiple_gtfs_matches = sum(reported_route_validation$matching_routes > 1L)
)

print(gtfs_processing_summary, width = Inf)
print(route_mention_summary, width = Inf)

# Ensure that all retained route-stop relationships are unique.
stopifnot(
  nrow(bus_route_stops) > 0L,
  !anyNA(bus_route_stops[c("feed_source", "route_id", "stop_id")]),
  
  anyDuplicated(
    bus_route_stops[c("feed_source", "route_id", "stop_id")]
  ) == 0L,
  
  anyDuplicated(
    reported_bus_routes[c("representative_post_id", "event_date", "route_code")]
  ) == 0L,
  
  anyDuplicated(reported_route_validation$route_code) == 0L,
  sum(reported_route_validation$announcement_days) == nrow(reported_bus_routes)
)

if (
  nrow(invalid_bus_coordinates) > 0L |
  nrow(unmatched_route_stop_pairs) > 0L
) {
  warning("GTFS reference or coordinate issues detected. Review audit.")
}

# Check expected announcement route coverage.
if (
  nrow(reported_route_validation) != 115L |
  nrow(reported_bus_routes) != 209L
) {
  warning("Reported route coverage differs from expected counts.")
}


# 8. Export datasets and processing audit -------------------

saveRDS(
  bus_route_stops,
  "01_data/reference/gtfs_bus_route_stop_mapping.rds"
)

saveRDS(
  reported_route_validation,
  "01_data/reference/gtfs_bus_route_validation.rds"
)

saveRDS(
  list(
    processing_engine = "Apache Spark SQL and R",
    processing_summary = gtfs_processing_summary,
    spark_execution_plan = spark_execution_plan,
    reported_bus_routes = reported_bus_routes,
    route_validation = reported_route_validation,
    route_validation_summary = route_validation_summary,
    route_mention_summary = route_mention_summary,
    unresolved_routes = unresolved_routes,
    route_stop_audit = route_stop_audit,
    routes_without_stops = routes_without_mapped_stops,
    unmatched_route_stop_pairs = unmatched_route_stop_pairs,
    invalid_bus_coordinates = invalid_bus_coordinates,
    historical_route_review = historical_route_review
  ),
  "03_outputs/audit/gtfs_route_stop_mapping_audit.rds"
)

message("GTFS route-stop mapping completed.")
message("Route-stop relationships: ", nrow(bus_route_stops))
message("Reported route codes: ", nrow(reported_route_validation))
message("Unmatched route codes: ", length(unmatched_route_codes))