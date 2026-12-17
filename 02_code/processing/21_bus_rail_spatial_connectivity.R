
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 21_bus_rail_spatial_connectivity.R
# Purpose: Measure geographical bus-rail connectivity
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(geosphere)


# 1. Load spatial reference datasets ------------------------

bus_route_stops <- readRDS(
  "01_data/reference/gtfs_bus_route_stop_mapping.rds"
)

rail_network_reference <- readRDS(
  "01_data/reference/gtfs_rail_network_reference.rds"
)

rail_station_crosswalk_refined <- readRDS(
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

reported_route_validation <- readRDS(
  "01_data/reference/gtfs_bus_route_validation.rds"
)

thresholds <- c(200, 400, 500)
primary_threshold <- 400


# 2. Prepare unique geographical coordinates ---------------

# Retain bus stops with recognised route codes and valid
# coordinates for geographical distance calculations.
valid_bus_stops <- bus_route_stops %>%
  filter(
    !is.na(route_code),
    is.finite(bus_lat),
    is.finite(bus_lon),
    abs(bus_lat) <= 90,
    abs(bus_lon) <= 180
  )

# Rail coordinates must already have passed validation.
stopifnot(
  all(is.finite(rail_network_reference$rail_lat)),
  all(is.finite(rail_network_reference$rail_lon)),
  all(abs(rail_network_reference$rail_lat) <= 90),
  all(abs(rail_network_reference$rail_lon) <= 180)
)

# Calculate distances using unique coordinate pairs rather
# than repeatedly calculating distances for shared locations.
bus_coordinate_reference <- valid_bus_stops %>%
  distinct(bus_lon, bus_lat) %>%
  arrange(bus_lon, bus_lat) %>%
  mutate(bus_coord_id = row_number())

rail_coordinate_reference <- rail_network_reference %>%
  distinct(rail_lon, rail_lat) %>%
  arrange(rail_lon, rail_lat) %>%
  mutate(rail_coord_id = row_number())

# Geosphere requires longitude followed by latitude.
bus_coords <- bus_coordinate_reference %>%
  select(bus_lon, bus_lat) %>%
  as.matrix()

rail_coords <- rail_coordinate_reference %>%
  select(rail_lon, rail_lat) %>%
  as.matrix()

stopifnot(
  nrow(bus_coords) > 0L,
  nrow(rail_coords) > 0L
)

benchmark_size <- tibble(
  unique_bus_coordinates = nrow(bus_coords),
  unique_rail_coordinates = nrow(rail_coords),
  total_coordinate_pairs =
    as.double(nrow(bus_coords)) * nrow(rail_coords)
)

print(benchmark_size, width = Inf)


# 3. Define distance calculation function ------------------

# Calculate distances from all unique bus coordinates
# to each unique railway coordinate.
# Both methods return distances in metres.

calculate_distances <- function(distance_function) {
  
  distances <- vapply(
    seq_len(nrow(rail_coords)),
    function(i) {
      distance_function(bus_coords, rail_coords[i, ])
    },
    numeric(nrow(bus_coords))
  )
  
  # Maintain matrix dimensions even for single-coordinate inputs.
  matrix(
    distances,
    nrow = nrow(bus_coords),
    ncol = nrow(rail_coords)
  )
}

# Haversine assumes a spherical Earth with mean radius
# of 6,371,000 metres.
haversine_distance <- function(p1, p2) {
  geosphere::distHaversine(p1, p2, r = 6371000)
}

# Karney calculates geodesic distances on the WGS84 ellipsoid.
karney_distance <- function(p1, p2) {
  geosphere::distGeo(p1, p2)
}


# 4. Benchmark Haversine and Karney -------------------------

# Repeat each algorithm three times using identical
# coordinate inputs to compare computational performance.

benchmark_results <- vector("list", 3L)

for (i in seq_len(3L)) {
  
  gc()
  
  haversine_time <- system.time({
    haversine_matrix <- calculate_distances(haversine_distance)
  })[["elapsed"]]
  
  gc()
  
  karney_time <- system.time({
    karney_matrix <- calculate_distances(karney_distance)
  })[["elapsed"]]
  
  benchmark_results[[i]] <- tibble(
    repetition = i,
    haversine_seconds = haversine_time,
    karney_seconds = karney_time
  )
}

distance_benchmark_runs <- bind_rows(benchmark_results)

# Confirm that both algorithms produced valid distance matrices.
stopifnot(
  identical(dim(haversine_matrix), dim(karney_matrix)),
  all(is.finite(haversine_matrix)),
  all(is.finite(karney_matrix)),
  all(haversine_matrix >= 0),
  all(karney_matrix >= 0)
)

# Summarise computational performance across repetitions.
distance_benchmark <- distance_benchmark_runs %>%
  pivot_longer(
    cols = c(haversine_seconds, karney_seconds),
    names_to = "method",
    values_to = "elapsed_seconds"
  ) %>%
  mutate(
    method = recode(
      method,
      haversine_seconds = "Haversine",
      karney_seconds = "Karney"
    )
  ) %>%
  group_by(method) %>%
  summarise(
    repetitions = n(),
    distance_calculations = length(karney_matrix),
    minimum_seconds = min(elapsed_seconds),
    median_seconds = median(elapsed_seconds),
    maximum_seconds = max(elapsed_seconds),
    .groups = "drop"
  )

print(distance_benchmark_runs)
print(distance_benchmark, width = Inf)


# 5. Compare distance agreement and thresholds -------------

# Evaluate distance differences for coordinate pairs
# classified as nearby by either method.
nearby_pairs <- haversine_matrix <= 500 |
  karney_matrix <= 500

stopifnot(any(nearby_pairs))

distance_difference <- abs(
  haversine_matrix[nearby_pairs] -
    karney_matrix[nearby_pairs]
)

distance_accuracy_summary <- tibble(
  nearby_coordinate_pairs = sum(nearby_pairs),
  mean_absolute_difference_m = mean(distance_difference),
  median_absolute_difference_m = median(distance_difference),
  maximum_absolute_difference_m = max(distance_difference),
  rmse_difference_m = sqrt(mean(distance_difference^2))
)

# Compare connectivity classifications at each threshold.
threshold_comparison <- bind_rows(
  lapply(thresholds, function(threshold) {
    
    hav_connected <- haversine_matrix <= threshold
    kar_connected <- karney_matrix <= threshold
    
    shared <- sum(hav_connected & kar_connected)
    combined <- sum(hav_connected | kar_connected)
    
    tibble(
      threshold_m = threshold,
      haversine_connections = sum(hav_connected),
      karney_connections = sum(kar_connected),
      shared_connections = shared,
      classification_disagreements = sum(hav_connected != kar_connected),
      haversine_only = sum(hav_connected & !kar_connected),
      karney_only = sum(kar_connected & !hav_connected),
      
      jaccard_similarity = if (combined > 0) {
        shared / combined
      } else {
        NA_real_
      }
    )
  })
)

print(distance_accuracy_summary, width = Inf)
print(threshold_comparison, width = Inf)

# Preserve benchmark results before constructing connectivity.
saveRDS(
  list(
    benchmark_size = benchmark_size,
    individual_runs = distance_benchmark_runs,
    computational_performance = distance_benchmark,
    distance_agreement = distance_accuracy_summary,
    threshold_comparison = threshold_comparison,
    primary_method = "Karney",
    comparison_method = "Haversine",
    thresholds_m = thresholds,
    primary_threshold_m = primary_threshold,
    r_version = R.version.string,
    geosphere_version = as.character(packageVersion("geosphere"))
  ),
  "03_outputs/audit/gtfs_distance_algorithm_benchmark.rds"
)


# 6. Construct Karney geographical connections -------------

# Reuse the final Karney benchmark matrix rather than
# recalculating geographical distances.
nearby_indices <- which(
  karney_matrix <= max(thresholds),
  arr.ind = TRUE
)

karney_nearby_pairs <- tibble(
  bus_coord_id = nearby_indices[, 1],
  rail_coord_id = nearby_indices[, 2],
  distance_m = karney_matrix[nearby_indices]
) %>%
  mutate(
    connected_200m = distance_m <= 200,
    connected_400m = distance_m <= 400,
    connected_500m = distance_m <= 500
  )

# Release large matrices after extracting nearby coordinates.
rm(haversine_matrix, karney_matrix, nearby_pairs, nearby_indices)
gc()

# Restore transport identifiers associated with each coordinate.
bus_coordinate_mapping <- valid_bus_stops %>%
  left_join(
    bus_coordinate_reference,
    by = c("bus_lon", "bus_lat")
  )

rail_coordinate_mapping <- rail_network_reference %>%
  left_join(
    rail_coordinate_reference,
    by = c("rail_lon", "rail_lat")
  )

stopifnot(
  !anyNA(bus_coordinate_mapping$bus_coord_id),
  !anyNA(rail_coordinate_mapping$rail_coord_id)
)

# Expand geographical pairs into route-stop-station relationships.
# Shared coordinates may represent multiple transport identifiers,
# so many-to-many relationships are intentional.
bus_rail_stop_matches <- karney_nearby_pairs %>%
  inner_join(
    bus_coordinate_mapping,
    by = "bus_coord_id",
    relationship = "many-to-many"
  ) %>%
  inner_join(
    rail_coordinate_mapping,
    by = "rail_coord_id",
    relationship = "many-to-many"
  ) %>%
  mutate(
    distance_method = "Karney",
    connectivity_source = "Current GTFS spatial proximity"
  )


# 7. Aggregate route-station connectivity ------------------

# Retain the minimum distance and number of distinct bus
# stops connecting each route to a railway station.

bus_rail_connectivity <- bus_rail_stop_matches %>%
  group_by(
    feed_source, route_id, route_code,
    station_code, origin
  ) %>%
  summarise(
    minimum_distance_m = min(distance_m),
    nearby_bus_stops = n_distinct(stop_id),
    stops_within_200m = n_distinct(stop_id[distance_m <= 200]),
    stops_within_400m = n_distinct(stop_id[distance_m <= 400]),
    stops_within_500m = n_distinct(stop_id[distance_m <= 500]),
    .groups = "drop"
  ) %>%
  mutate(
    connected_200m = minimum_distance_m <= 200,
    connected_400m = minimum_distance_m <= 400,
    connected_500m = minimum_distance_m <= 500,
    distance_method = "Karney",
    connectivity_source = "Current GTFS spatial proximity"
  ) %>%
  arrange(route_code, minimum_distance_m)

# Evaluate connectivity under all three distance thresholds.
spatial_threshold_summary <- bind_rows(
  lapply(thresholds, function(threshold) {
    
    connected <- bus_rail_connectivity %>%
      filter(minimum_distance_m <= threshold)
    
    tibble(
      threshold_m = threshold,
      route_station_connections = nrow(connected),
      connected_bus_routes = n_distinct(
        connected$feed_source, connected$route_id
      ),
      connected_route_codes = n_distinct(connected$route_code),
      connected_rail_stations = n_distinct(connected$origin)
    )
  })
)

print(spatial_threshold_summary, width = Inf)


# 8. Validate spatial connectivity of reported routes ------

# Count distinct railway stations connected to each
# public-facing bus route at the three distance thresholds.
reported_connectivity_summary <- bus_rail_connectivity %>%
  group_by(route_code) %>%
  summarise(
    stations_within_200m = n_distinct(origin[connected_200m]),
    stations_within_400m = n_distinct(origin[connected_400m]),
    stations_within_500m = n_distinct(origin[connected_500m]),
    .groups = "drop"
  )

# Evaluate spatial connectivity for uniquely matched GTFS routes.
reported_spatial_validation <- reported_route_validation %>%
  filter(matching_routes == 1L) %>%
  left_join(reported_connectivity_summary, by = "route_code") %>%
  mutate(
    across(
      starts_with("stations_within_"),
      ~ coalesce(.x, 0L)
    ),
    
    spatial_status = case_when(
      stations_within_400m > 0L ~ "Connection within 400m",
      stations_within_500m > 0L ~ "Connection within 500m only",
      TRUE ~ "No connection detected within 500m"
    )
  )

reported_spatial_summary <- reported_spatial_validation %>%
  group_by(spatial_status) %>%
  summarise(
    unique_route_codes = n(),
    route_day_mentions = sum(announcement_days),
    .groups = "drop"
  )

print(reported_spatial_summary, width = Inf)

# Preserve routes without a primary spatial connection.
unresolved_spatial_routes <- reported_spatial_validation %>%
  filter(stations_within_400m == 0L)


# 9. Validate geographical connectivity --------------------

# Check distance ranges, identifier integrity and nested
# threshold classifications.
stopifnot(
  nrow(bus_rail_connectivity) > 0L,
  
  anyDuplicated(
    bus_rail_connectivity[c("feed_source", "route_id", "station_code")]
  ) == 0L,
  
  all(is.finite(bus_rail_connectivity$minimum_distance_m)),
  
  all(
    bus_rail_connectivity$minimum_distance_m >= 0 &
      bus_rail_connectivity$minimum_distance_m <= 500
  ),
  
  all(
    bus_rail_connectivity$station_code %in%
      rail_station_crosswalk_refined$station_code
  ),
  
  all(
    !bus_rail_connectivity$connected_200m |
      bus_rail_connectivity$connected_400m
  ),
  
  all(
    !bus_rail_connectivity$connected_400m |
      bus_rail_connectivity$connected_500m
  ),
  
  all(
    bus_rail_connectivity$stops_within_200m <=
      bus_rail_connectivity$stops_within_400m
  ),
  
  all(
    bus_rail_connectivity$stops_within_400m <=
      bus_rail_connectivity$stops_within_500m
  ),
  
  nrow(reported_spatial_validation) ==
    sum(reported_route_validation$matching_routes == 1L)
)

# Compare coordinate-pair counts against reference values.
if (
  nrow(karney_nearby_pairs) != 1058L |
  sum(karney_nearby_pairs$connected_200m) != 302L |
  sum(karney_nearby_pairs$connected_400m) != 707L
) {
  warning("Spatial coordinate coverage differs from expected counts.")
}


# 10. Export geographical reference datasets and audit ------

saveRDS(
  karney_nearby_pairs,
  "01_data/reference/gtfs_karney_coordinate_pairs.rds"
)

saveRDS(
  bus_rail_stop_matches,
  "01_data/reference/gtfs_bus_rail_stop_matches.rds"
)

saveRDS(
  bus_rail_connectivity,
  "01_data/reference/gtfs_bus_rail_connectivity.rds"
)

saveRDS(
  list(
    distance_method = "Karney",
    primary_threshold_m = primary_threshold,
    sensitivity_thresholds_m = c(200, 500),
    bus_coordinate_reference = bus_coordinate_reference,
    rail_coordinate_reference = rail_coordinate_reference,
    threshold_summary = spatial_threshold_summary,
    reported_routes = reported_spatial_validation,
    reported_spatial_summary = reported_spatial_summary,
    unresolved_spatial_routes = unresolved_spatial_routes,
    excluded_bus_stop_records = nrow(bus_route_stops) - nrow(valid_bus_stops)
  ),
  "03_outputs/audit/gtfs_spatial_connectivity_audit.rds"
)

message("Bus-rail spatial connectivity completed.")
message("Nearby coordinate pairs: ", nrow(karney_nearby_pairs))
message("Route-station connections: ", nrow(bus_rail_connectivity))
message(
  "Primary 400m connections: ",
  sum(bus_rail_connectivity$connected_400m)
)