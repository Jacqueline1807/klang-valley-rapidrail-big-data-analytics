
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 25_disruption_geographical_exposure.R
# Purpose: Construct station-level geographical exposure
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)


# 1. Load disruption and geographical references -----------

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

rail_mention_resolved <- readRDS(
  "01_data/intermediate/disruption_station_mentions_resolved_refined.rds"
)

station_mentions_contextual <- readRDS(
  "01_data/intermediate/disruption_station_mentions_contextual_refined.rds"
)

station_alias_dictionary <- readRDS(
  "01_data/reference/disruption_station_dictionary_refined.rds"
)

post_line_evidence_refined <- readRDS(
  "01_data/intermediate/disruption_post_line_evidence_refined.rds"
)

rail_network_reference <- readRDS(
  "01_data/reference/gtfs_rail_network_reference.rds"
)

integrated_bus_rail_reference <- readRDS(
  "01_data/reference/gtfs_integrated_bus_rail_reference.rds"
)

localized_bus_exposure_candidates <- readRDS(
  "01_data/intermediate/disruption_localized_bus_exposure_candidates.rds"
)

affected_bus_stops_unique_refined <- readRDS(
  "01_data/intermediate/disruption_affected_bus_stops_unique_refined.rds"
)

route_mapping_audit <- readRDS(
  "03_outputs/audit/gtfs_route_stop_mapping_audit.rds"
)

# Construct one record per announcement.
post_reference <- event_classified %>%
  select(
    representative_post_id, record_id,
    analysis_text, transport_mode_candidate
  ) %>%
  distinct()

stopifnot(
  nrow(post_reference) > 0L,
  anyDuplicated(post_reference$representative_post_id) == 0L
)

rail_modes <- c("Rail candidate", "Mixed rail and bus evidence")

accepted_resolution_types <- c(
  "Unique identifier candidate",
  "Resolved by local transport mode",
  "Provisional single-line resolution"
)


# 2. Identify railway station and local issue exposure ------

# Retain contextually resolved station references.
eligible_rail_station_mentions <- rail_mention_resolved %>%
  filter(
    contextual_resolution %in% accepted_resolution_types,
    mention_role %in% c(
      "Explicit station reference",
      "Transport-associated name"
    )
  ) %>%
  inner_join(
    post_reference %>%
      select(representative_post_id, transport_mode_candidate),
    by = "representative_post_id"
  ) %>%
  filter(transport_mode_candidate %in% rail_modes) %>%
  left_join(
    station_mentions_contextual %>%
      select(mention_id, preceding_text, following_text),
    by = "mention_id"
  )

# Identify disruption terminology immediately preceding
# a station reference, allowing up to six intervening words.
local_issue_pattern <- paste0(
  "\\b(?:gangguan teknikal|masalah teknikal|",
  "gangguan sementara|kerosakan|technical issue|",
  "technical fault|signal failure|tren bergerak perlahan|",
  "train moving slowly|kerja penyelenggaraan|",
  "maintenance works|kerosakan struktur jejambat|",
  "jajaran landasan yang bengkok)",
  "(?:\\s+[a-z0-9]+){0,6}",
  "\\s+(?:di|at|near|berhampiran|melalui|through)",
  "(?:\\s+(?:stesen|station|lrt|mrt|monorail|monorel))*",
  "\\s*$"
)

rail_station_evidence <- eligible_rail_station_mentions %>%
  mutate(
    local_issue_evidence = coalesce(
      str_detect(preceding_text, local_issue_pattern),
      FALSE
    )
  )

# Preserve general station mentions separately from
# possible local disruption locations.
rail_station_mention_exposure <- rail_station_evidence %>%
  distinct(representative_post_id, station_code, origin) %>%
  mutate(
    exposure_type = "rail_station_mention",
    minimum_distance_m = NA_real_,
    route_code = NA_character_
  )

rail_local_issue_exposure <- rail_station_evidence %>%
  filter(local_issue_evidence) %>%
  distinct(representative_post_id, station_code, origin) %>%
  mutate(
    exposure_type = "rail_local_issue_candidate",
    minimum_distance_m = NA_real_,
    route_code = NA_character_
  )


# 3. Identify railway line exposure ------------------------

# Translate extracted rail line labels into GTFS route IDs.
line_to_gtfs <- c(
  LRT_Kelana_Jaya = "KJ",
  LRT_Ampang = "AG",
  LRT_Sri_Petaling = "PH",
  MRT_Kajang = "MRT",
  MRT_Putrajaya = "PYL",
  KL_Monorail = "MR",
  LRT_Shah_Alam = "SA"
)

# Recognise additional Shah Alam Line terminology.
shah_alam_line_reference <- post_reference %>%
  transmute(
    representative_post_id,
    shah_alam_line_mentioned = str_detect(
      analysis_text,
      regex(
        paste0(
          "\\blaluan\\s+(?:lrt\\s+)?shah alam\\b|",
          "\\bshah alam\\s+line\\b|",
          "\\blrt\\s*3\\b"
        ),
        ignore_case = TRUE
      )
    )
  )

reported_rail_lines <- post_line_evidence_refined %>%
  left_join(
    shah_alam_line_reference,
    by = "representative_post_id"
  ) %>%
  mutate(
    final_rail_lines = map2(
      mentioned_rail_lines,
      shah_alam_line_mentioned,
      function(lines, shah_alam) {
        if (isTRUE(shah_alam)) {
          sort(unique(c(lines, "LRT_Shah_Alam")))
        } else {
          lines
        }
      }
    )
  ) %>%
  filter(transport_mode_candidate %in% rail_modes) %>%
  select(representative_post_id, final_rail_lines) %>%
  unnest_longer(final_rail_lines, values_to = "rail_line") %>%
  mutate(
    gtfs_route_id = unname(line_to_gtfs[rail_line])
  ) %>%
  distinct()

# Preserve line references without a corresponding GTFS line.
unmapped_rail_lines <- reported_rail_lines %>%
  filter(
    is.na(gtfs_route_id) |
      !gtfs_route_id %in% rail_network_reference$gtfs_route_id
  )

# Associate each reported line with its network stations,
# including shared railway station relationships.
rail_line_exposure <- reported_rail_lines %>%
  filter(!is.na(gtfs_route_id)) %>%
  inner_join(
    rail_network_reference %>%
      distinct(gtfs_route_id, station_code, origin),
    by = "gtfs_route_id",
    relationship = "many-to-many"
  ) %>%
  transmute(
    representative_post_id,
    station_code,
    origin,
    exposure_type = "rail_line_report",
    minimum_distance_m = NA_real_,
    route_code = gtfs_route_id
  ) %>%
  distinct()


# 4. Identify direct bus stop text references --------------

# Construct railway mode memberships for each station.
station_mode_reference <- rail_network_reference %>%
  mutate(
    rail_mode = case_when(
      gtfs_route_id %in% c("AG", "PH", "KJ", "SA") ~ "lrt",
      gtfs_route_id %in% c("MRT", "PYL") ~ "mrt",
      gtfs_route_id == "MR" ~ "monorail",
      TRUE ~ "other"
    )
  ) %>%
  distinct(station_code, rail_mode)

# Detect affected bus stops explicitly named after railway
# stations, such as LRT Ampang Park or MRT Taman Midah.
bus_stop_rail_text <- affected_bus_stops_unique_refined %>%
  mutate(
    stop_name_only = str_remove(
      refined_stop_name,
      "^[a-z]{1,3}[0-9]{1,5}[a-z]?\\s+"
    ),
    
    rail_mode = str_extract(
      stop_name_only,
      "^(?:lrt|mrt|monorel|monorail)\\b"
    ),
    
    rail_mode = recode(rail_mode, monorel = "monorail"),
    
    alias = str_remove(
      stop_name_only,
      "^(?:lrt|mrt|monorel|monorail)\\s+"
    )
  ) %>%
  filter(!is.na(rail_mode))

# Require station name and transportation mode agreement.
bus_stop_text_candidates <- bus_stop_rail_text %>%
  inner_join(
    station_alias_dictionary,
    by = "alias",
    relationship = "many-to-many"
  ) %>%
  inner_join(
    station_mode_reference,
    by = c("station_code", "rail_mode")
  ) %>%
  group_by(affected_stop_id) %>%
  mutate(
    station_candidate_count = n_distinct(station_code)
  ) %>%
  ungroup()

# Accept only uniquely identified railway stations.
bus_stop_text_exposure <- bus_stop_text_candidates %>%
  filter(station_candidate_count == 1L) %>%
  transmute(
    representative_post_id,
    station_code,
    origin,
    exposure_type = "bus_stop_text_reference",
    minimum_distance_m = NA_real_,
    route_code = NA_character_
  ) %>%
  distinct()


# 5. Identify affected bus stop spatial exposure -----------

# Reuse Karney distances from the resolved affected stops.
# Retain the closest affected stop for each route-station pair.
bus_stop_spatial_exposure <- localized_bus_exposure_candidates %>%
  group_by(
    representative_post_id,
    station_code,
    origin,
    route_code
  ) %>%
  summarise(
    minimum_distance_m = min(minimum_distance_m),
    .groups = "drop"
  ) %>%
  mutate(exposure_type = "bus_stop_proximity")


# 6. Identify bus route spatial and historical exposure ----

# Reuse previously extracted announcement-route relationships.
post_bus_route_reference <- route_mapping_audit$reported_bus_routes %>%
  distinct(representative_post_id, route_code)

# Associate reported bus routes with candidate rail stations.
# Keep geographical and documentary evidence distinguishable.
bus_route_exposure <- post_bus_route_reference %>%
  inner_join(
    integrated_bus_rail_reference,
    by = "route_code",
    relationship = "many-to-many"
  ) %>%
  transmute(
    representative_post_id,
    station_code,
    origin,
    
    exposure_type = case_when(
      connectivity_source == "Documented historical connectivity" ~
        "bus_route_historical",
      TRUE ~ "bus_route_proximity"
    ),
    
    minimum_distance_m,
    route_code
  ) %>%
  distinct()

# Retain routes without any resolved station connection.
unresolved_post_bus_routes <- post_bus_route_reference %>%
  anti_join(
    integrated_bus_rail_reference %>% distinct(route_code),
    by = "route_code"
  )


# 7. Integrate all geographical exposure types -------------

# Preserve the seven evidence types rather than collapsing
# all relationships into a single disruption indicator.
geographical_exposure_reference <- bind_rows(
  rail_local_issue_exposure,
  rail_station_mention_exposure,
  rail_line_exposure,
  bus_stop_text_exposure,
  bus_stop_spatial_exposure,
  bus_route_exposure
) %>%
  distinct() %>%
  mutate(
    spatial_evidence = exposure_type %in% c(
      "bus_stop_proximity",
      "bus_route_proximity"
    ),
    
    eligible_200m = if_else(
      spatial_evidence, minimum_distance_m <= 200, NA
    ),
    
    eligible_400m = if_else(
      spatial_evidence, minimum_distance_m <= 400, NA
    ),
    
    eligible_500m = if_else(
      spatial_evidence, minimum_distance_m <= 500, NA
    )
  )

# Apply 400m only to distance-based evidence.
# Non-spatial evidence does not require a measured distance.
primary_geographical_exposure <- geographical_exposure_reference %>%
  filter(!spatial_evidence | coalesce(eligible_400m, FALSE))


# 8. Audit geographical coverage ---------------------------

# Summarise coverage at each geographical evidence level.
summarise_exposure <- function(data) {
  data %>%
    group_by(exposure_type) %>%
    summarise(
      announcements = n_distinct(representative_post_id),
      rail_stations = n_distinct(origin),
      total_relationships = n(),
      announcement_station_pairs = n_distinct(
        representative_post_id, origin
      ),
      .groups = "drop"
    )
}

geographical_exposure_summary <- summarise_exposure(
  geographical_exposure_reference
)

primary_exposure_summary <- summarise_exposure(
  primary_geographical_exposure
)

# Preserve every announcement, including those without
# any resolved geographical exposure.
post_geographical_coverage <- post_reference %>%
  left_join(
    primary_geographical_exposure %>%
      group_by(representative_post_id) %>%
      summarise(
        candidate_station_count = n_distinct(origin),
        evidence_type_count = n_distinct(exposure_type),
        .groups = "drop"
      ),
    by = "representative_post_id"
  ) %>%
  mutate(
    candidate_station_count = coalesce(candidate_station_count, 0L),
    evidence_type_count = coalesce(evidence_type_count, 0L),
    
    geographical_status = case_when(
      candidate_station_count > 0L ~
        "Geographical exposure candidate available",
      TRUE ~ "No station-level exposure resolved"
    )
  )

geographical_coverage_summary <- post_geographical_coverage %>%
  count(geographical_status) %>%
  mutate(percentage = round(100 * n / sum(n), 2))

mode_coverage_summary <- post_geographical_coverage %>%
  count(transport_mode_candidate, geographical_status)

print(geographical_exposure_summary, width = Inf)
print(primary_exposure_summary, width = Inf)
print(geographical_coverage_summary, width = Inf)
print(mode_coverage_summary, n = Inf)


# 9. Validate geographical exposure integrity --------------

exposure_levels <- c(
  "rail_local_issue_candidate",
  "rail_station_mention",
  "rail_line_report",
  "bus_stop_text_reference",
  "bus_stop_proximity",
  "bus_route_proximity",
  "bus_route_historical"
)

spatial_distances <- geographical_exposure_reference %>%
  filter(spatial_evidence) %>%
  pull(minimum_distance_m)

stopifnot(
  nrow(post_geographical_coverage) == nrow(post_reference),
  
  anyDuplicated(
    post_geographical_coverage$representative_post_id
  ) == 0L,
  
  all(
    geographical_exposure_reference$representative_post_id %in%
      post_reference$representative_post_id
  ),
  
  all(
    geographical_exposure_reference$origin %in%
      rail_network_reference$origin
  ),
  
  !anyNA(
    geographical_exposure_reference[
      c("station_code", "origin", "exposure_type")
    ]
  ),
  
  all(
    geographical_exposure_reference$exposure_type %in%
      exposure_levels
  ),
  
  anyDuplicated(geographical_exposure_reference) == 0L,
  
  all(is.finite(spatial_distances)),
  all(spatial_distances >= 0 & spatial_distances <= 500),
  
  all(
    is.na(
      geographical_exposure_reference$minimum_distance_m[
        !geographical_exposure_reference$spatial_evidence
      ]
    )
  )
)

if (nrow(post_reference) != 522L) {
  warning("Announcement coverage differs from expected 522 posts.")
}


# 10. Export geographical exposure datasets ----------------

saveRDS(
  geographical_exposure_reference,
  "01_data/intermediate/disruption_geographical_exposure_reference.rds"
)

saveRDS(
  primary_geographical_exposure,
  "01_data/intermediate/disruption_primary_geographical_exposure.rds"
)

saveRDS(
  post_geographical_coverage,
  "01_data/intermediate/disruption_post_geographical_coverage.rds"
)

saveRDS(
  unresolved_post_bus_routes,
  "01_data/intermediate/disruption_unresolved_post_bus_routes.rds"
)

saveRDS(
  list(
    exposure_summary = geographical_exposure_summary,
    primary_exposure_summary = primary_exposure_summary,
    post_coverage = post_geographical_coverage,
    coverage_summary = geographical_coverage_summary,
    mode_coverage_summary = mode_coverage_summary,
    local_rail_evidence = rail_station_evidence,
    bus_stop_text_candidates = bus_stop_text_candidates,
    unmapped_rail_lines = unmapped_rail_lines,
    primary_threshold_m = 400,
    sensitivity_thresholds_m = c(200, 500)
  ),
  "03_outputs/audit/disruption_geographical_exposure_audit.rds"
)

message("Geographical exposure classification completed.")
message("Total relationships: ", nrow(geographical_exposure_reference))
message("Primary relationships: ", nrow(primary_geographical_exposure))
message(
  "Announcements with geographical candidates: ",
  sum(post_geographical_coverage$candidate_station_count > 0L)
)