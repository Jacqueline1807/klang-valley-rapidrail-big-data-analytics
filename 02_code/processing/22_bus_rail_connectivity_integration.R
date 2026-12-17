
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 22_bus_rail_connectivity_integration.R
# Purpose: Integrate spatial and historical connectivity
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)


# 1. Load connectivity and validation datasets --------------

bus_rail_connectivity <- readRDS(
  "01_data/reference/gtfs_bus_rail_connectivity.rds"
)

historical_bus_reference <- readRDS(
  "01_data/reference/gtfs_historical_bus_reference.rds"
)

route_validation_extended <- readRDS(
  "01_data/reference/gtfs_bus_route_validation_extended.rds"
)

rail_station_crosswalk_refined <- readRDS(
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

route_mapping_audit <- readRDS(
  "03_outputs/audit/gtfs_route_stop_mapping_audit.rds"
)

reported_bus_routes <- route_mapping_audit$reported_bus_routes


# 2. Prepare current spatial connectivity ------------------

# Preserve Karney distances and all three spatial thresholds.
# Current GTFS connectivity does not establish historical
# route availability on individual event dates.

current_connectivity <- bus_rail_connectivity %>%
  transmute(
    route_code,
    station_code,
    origin,
    feed_source,
    route_id,
    minimum_distance_m,
    connected_200m,
    connected_400m,
    connected_500m,
    distance_method = "Karney",
    connectivity_source = "Current GTFS spatial proximity",
    evidence_source = "Prasarana GTFS static reference",
    
    source_url = case_when(
      feed_source == "Rapid Bus KL" ~
        "https://api.data.gov.my/gtfs-static/prasarana?category=rapid-bus-kl",
      
      feed_source == "MRT Feeder Bus" ~
        "https://api.data.gov.my/gtfs-static/prasarana?category=rapid-bus-mrtfeeder",
      
      TRUE ~ NA_character_
    ),
    
    historical_availability_confirmed = FALSE
  )


# 3. Prepare documented historical connectivity ------------

# Retain only documented connections matched to actual
# ridership stations.
# Spatial distances remain NA because they were not measured.

historical_connectivity <- historical_bus_reference %>%
  filter(station_validation == "Matched ridership station") %>%
  transmute(
    route_code,
    station_code,
    origin,
    feed_source = NA_character_,
    route_id = NA_character_,
    minimum_distance_m = NA_real_,
    connected_200m = NA,
    connected_400m = NA,
    connected_500m = NA,
    distance_method = NA_character_,
    connectivity_source = "Documented historical connectivity",
    evidence_source,
    source_url,
    historical_availability_confirmed = FALSE
  )


# 4. Integrate connectivity evidence ------------------------

# Accept documented historical connections and current
# spatial connections within 400m as primary candidates.
# Retain connections within 500m for sensitivity analysis.

integrated_bus_rail_reference <- bind_rows(
  current_connectivity,
  historical_connectivity
) %>%
  mutate(
    primary_connectivity_candidate = case_when(
      connectivity_source == "Documented historical connectivity" ~ TRUE,
      connectivity_source == "Current GTFS spatial proximity" ~ connected_400m,
      TRUE ~ FALSE
    )
  ) %>%
  arrange(route_code, station_code)

# Summarise connectivity coverage by evidence source.
connectivity_source_summary <- integrated_bus_rail_reference %>%
  group_by(connectivity_source) %>%
  summarise(
    total_relationships = n(),
    primary_candidate_relationships = sum(primary_connectivity_candidate),
    unique_route_codes = n_distinct(route_code),
    unique_rail_stations = n_distinct(origin),
    .groups = "drop"
  )

print(connectivity_source_summary, width = Inf)


# 5. Evaluate connectivity of reported bus routes ------------

# Count distinct candidate railway stations for each route.
integrated_route_lookup <- integrated_bus_rail_reference %>%
  group_by(route_code) %>%
  summarise(
    spatial_station_candidates = n_distinct(
      origin[
        connectivity_source == "Current GTFS spatial proximity" &
          primary_connectivity_candidate
      ]
    ),
    
    historical_station_candidates = n_distinct(
      origin[
        connectivity_source == "Documented historical connectivity"
      ]
    ),
    
    extended_spatial_candidates = n_distinct(
      origin[
        connectivity_source == "Current GTFS spatial proximity"
      ]
    ),
    
    .groups = "drop"
  )

# Retain all reported routes, including those without
# resolved railway station connections.

final_route_connectivity_audit <- route_validation_extended %>%
  left_join(integrated_route_lookup, by = "route_code") %>%
  mutate(
    across(
      c(
        spatial_station_candidates,
        historical_station_candidates,
        extended_spatial_candidates
      ),
      ~ coalesce(.x, 0L)
    ),
    
    final_connectivity_status = case_when(
      spatial_station_candidates > 0L &
        historical_station_candidates > 0L ~
        "Both spatial and historical evidence",
      
      spatial_station_candidates > 0L ~
        "Current GTFS spatial candidate",
      
      historical_station_candidates > 0L ~
        "Historical documented candidate",
      
      extended_spatial_candidates > 0L ~
        "Extended proximity only",
      
      TRUE ~ "Connectivity unresolved"
    )
  )

final_connectivity_summary <- final_route_connectivity_audit %>%
  group_by(final_connectivity_status) %>%
  summarise(
    unique_route_codes = n(),
    route_day_mentions = sum(announcement_days),
    .groups = "drop"
  )

print(final_connectivity_summary, width = Inf)


# 6. Preserve unresolved connectivity evidence -------------

# Do not assign railway stations to routes without
# sufficient geographical or documentary evidence.

unresolved_connectivity_routes <- final_route_connectivity_audit %>%
  filter(final_connectivity_status == "Connectivity unresolved")

unresolved_connectivity_review <- reported_bus_routes %>%
  filter(route_code %in% unresolved_connectivity_routes$route_code) %>%
  left_join(
    event_classified %>%
      select(
        representative_post_id,
        event_date,
        record_id,
        verification_tier,
        transport_mode_candidate,
        analysis_text
      ),
    by = c("representative_post_id", "event_date")
  ) %>%
  arrange(route_code, event_date)

print(unresolved_connectivity_routes, n = Inf)


# 7. Validate integrated connectivity -----------------------

# Ensure that both evidence sources remain preserved and
# every candidate refers to a valid ridership station.

stopifnot(
  nrow(integrated_bus_rail_reference) ==
    nrow(current_connectivity) + nrow(historical_connectivity),
  
  all(
    integrated_bus_rail_reference$origin %in%
      rail_station_crosswalk_refined$origin
  ),
  
  !anyNA(integrated_bus_rail_reference$route_code),
  !anyNA(integrated_bus_rail_reference$station_code),
  !anyNA(integrated_bus_rail_reference$primary_connectivity_candidate),
  
  all(is.na(historical_connectivity$minimum_distance_m)),
  all(is.na(historical_connectivity$connected_400m)),
  
  all(
    current_connectivity$minimum_distance_m >= 0 &
      current_connectivity$minimum_distance_m <= 500
  ),
  
  nrow(final_route_connectivity_audit) ==
    nrow(route_validation_extended),
  
  anyDuplicated(final_route_connectivity_audit$route_code) == 0L,
  
  sum(final_route_connectivity_audit$announcement_days) ==
    nrow(reported_bus_routes)
)

if (
  nrow(final_route_connectivity_audit) != 115L |
  sum(final_route_connectivity_audit$announcement_days) != 209L
) {
  warning("Reported route coverage differs from expected counts.")
}


# 8. Export integrated connectivity and audit ----------------

saveRDS(
  integrated_bus_rail_reference,
  "01_data/reference/gtfs_integrated_bus_rail_reference.rds"
)

saveRDS(
  final_route_connectivity_audit,
  "03_outputs/audit/gtfs_final_route_connectivity_audit.rds"
)

saveRDS(
  unresolved_connectivity_review,
  "03_outputs/audit/gtfs_unresolved_connectivity_review.rds"
)

saveRDS(
  list(
    primary_threshold_m = 400,
    sensitivity_thresholds_m = c(200, 500),
    connectivity_source_summary = connectivity_source_summary,
    final_connectivity_summary = final_connectivity_summary,
    unresolved_routes = unresolved_connectivity_routes,
    historical_availability_confirmed = FALSE
  ),
  "03_outputs/audit/gtfs_connectivity_integration_audit.rds"
)

message("Bus-rail connectivity integration completed.")
message("Total relationships: ", nrow(integrated_bus_rail_reference))
message(
  "Primary candidate relationships: ",
  sum(integrated_bus_rail_reference$primary_connectivity_candidate)
)
message("Unresolved routes: ", nrow(unresolved_connectivity_routes))
