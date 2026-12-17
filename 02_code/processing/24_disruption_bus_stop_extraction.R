
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 24_disruption_bus_stop_extraction.R
# Purpose: Extract and resolve specifically affected bus stops
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)


# 1. Load disruption and spatial datasets -------------------

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

disruption_posts <- readRDS(
  "01_data/intermediate/disruption_posts_deduplicated.rds"
)

bus_route_stops <- readRDS(
  "01_data/reference/gtfs_bus_route_stop_mapping.rds"
)

bus_rail_stop_matches <- readRDS(
  "01_data/reference/gtfs_bus_rail_stop_matches.rds"
)

route_mapping_audit <- readRDS(
  "03_outputs/audit/gtfs_route_stop_mapping_audit.rds"
)

# Recover original formatting because line breaks and
# numbering are important for identifying bus stop lists.
bus_stop_extraction_input <- event_classified %>%
  select(representative_post_id, record_id, analysis_text) %>%
  distinct() %>%
  left_join(
    disruption_posts %>%
      select(representative_post_id, verified_full_text, original_text),
    by = "representative_post_id"
  ) %>%
  mutate(
    extraction_text = coalesce(
      na_if(str_trim(verified_full_text), ""),
      na_if(str_trim(original_text), ""),
      analysis_text
    ),
    
    extraction_text = str_replace_all(
      extraction_text,
      "[\\u200B-\\u200D\\uFEFF\\u00AD\\u034F\\u2060]",
      ""
    )
  )

stopifnot(
  !anyNA(bus_stop_extraction_input$extraction_text),
  anyDuplicated(
    bus_stop_extraction_input$representative_post_id
  ) == 0L
)


# 2. Define affected bus stop extraction rules --------------

# Identify Malay and English headings describing affected,
# skipped or temporarily unserviceable bus stops.
affected_stop_heading_pattern <- regex(
  paste0(
    "\\b(?:",
    "hentian(?:\\s+bas)?\\s+(?:yang\\s+)?",
    "(?:ditinggalkan|tidak dapat dilalui|",
    "tidak dapat disinggahi|tidak dilalui|",
    "tidak dapat diservis|terjejas)",
    "|unserviceable\\s+(?:bus\\s+)?stops?",
    "|affected\\s+bus\\s+stops?",
    "|skipped\\s+(?:bus\\s+)?stops?",
    "|bus\\s+stops?\\s+not\\s+served",
    ")\\b\\s*[:：]?"
  ),
  ignore_case = TRUE
)

# Stop extraction when unrelated announcement sections begin.
affected_stop_end_pattern <- regex(
  paste0(
    "\\b(?:segala kesulitan|sebarang kesulitan|",
    "any inconvenience|we sincerely regret|",
    "we apologise|we apologize|",
    "penumpang dinasihatkan|passengers are advised|",
    "lihat seterusnya|see more|see less|",
    "affected routes|laluan terjejas)\\b",
    "|\\*{2,}",
    "|\\b(?:info|update|kemaskini)\\s*:"
  ),
  ignore_case = TRUE
)

extract_affected_stop_sections <- function(x) {
  
  empty_result <- tibble(
    section_id = integer(),
    section_heading = character(),
    section_text = character()
  )
  
  if (is.na(x) || !nzchar(x)) return(empty_result)
  
  positions <- str_locate_all(
    x, affected_stop_heading_pattern
  )[[1]]
  
  if (nrow(positions) == 0L) return(empty_result)
  
  map_dfr(seq_len(nrow(positions)), function(i) {
    
    section_start <- positions[i, 2] + 1L
    
    section_end <- if (i < nrow(positions)) {
      positions[i + 1L, 1] - 1L
    } else {
      str_length(x)
    }
    
    section_body <- str_sub(x, section_start, section_end)
    
    end_position <- str_locate(
      section_body, affected_stop_end_pattern
    )[1, 1]
    
    if (!is.na(end_position)) {
      section_body <- if (end_position == 1L) {
        ""
      } else {
        str_sub(section_body, 1L, end_position - 1L)
      }
    }
    
    tibble(
      section_id = i,
      section_heading = str_sub(
        x, positions[i, 1], positions[i, 2]
      ),
      section_text = str_trim(section_body)
    )
  })
}


# 3. Parse individual bus stops -----------------------------

# Support both numbered and unnumbered stop lists.
split_affected_stop_list <- function(x) {
  
  empty_result <- tibble(
    stop_item = character(),
    parsing_method = character()
  )
  
  if (is.na(x) || !nzchar(str_trim(x))) {
    return(empty_result)
  }
  
  # Recover an observed formatting issue where 8)
  # is displayed as a sunglasses emoji.
  x <- str_replace_all(x, "\U0001F60E", "8)")
  
  numbered_pattern <- "(?<!\\S)\\d{1,2}\\s*[.)]\\s*"
  
  if (str_detect(x, numbered_pattern)) {
    items <- str_split(x, numbered_pattern)[[1]]
    method <- "Numbered list"
  } else {
    items <- str_split(x, "\\r?\\n|;")[[1]]
    method <- "Unnumbered list"
  }
  
  items <- str_squish(items)
  items <- items[!is.na(items) & nzchar(items)]
  
  tibble(
    stop_item = items,
    parsing_method = rep(method, length(items))
  )
}

normalize_spatial_text <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", " ") %>%
    str_squish()
}

affected_stop_sections <- bus_stop_extraction_input %>%
  mutate(
    extracted_sections = map(
      extraction_text, extract_affected_stop_sections
    ),
    n_sections = map_int(extracted_sections, nrow)
  )

affected_bus_stop_mentions <- affected_stop_sections %>%
  select(representative_post_id, record_id, extracted_sections) %>%
  unnest(extracted_sections) %>%
  mutate(
    individual_stops = map(section_text, split_affected_stop_list)
  ) %>%
  unnest(individual_stops) %>%
  mutate(
    normalized_stop_name = normalize_spatial_text(stop_item),
    stop_mention_id = row_number()
  )


# 4. Refine and standardise extracted stop names ------------

# Remove unrelated announcement text attached to stop names.
stop_tail_pattern <- regex(
  paste0(
    "\\b(?:laluan yang terlibat|the routes involved|",
    "bcc akan|bcc will|all inconvenience|any inconvenience|",
    "segala kesulitan|sebarang kesulitan)\\b.*"
  ),
  ignore_case = TRUE,
  dotall = TRUE
)

clean_stop_item <- function(x) {
  x %>%
    str_remove(stop_tail_pattern) %>%
    str_squish()
}

public_code_pattern <- "^[a-z]{1,3}[0-9]{1,5}[a-z]?\\b"

canonical_stop_name <- function(x) {
  
  x <- normalize_spatial_text(x)
  
  # Correct an observed missing-space issue.
  x <- str_replace(x, "^kl532(?=masjid\\b)", "kl532 ")
  
  # Move trailing public stop codes to the beginning.
  suffix_pattern <- paste0(
    "^(.+?)\\s+",
    "((?:sa|kl|pj|sj|aj|sl)[0-9]{1,5}[a-z]?)$"
  )
  
  x <- if_else(
    !str_detect(x, public_code_pattern),
    str_replace(x, suffix_pattern, "\\2 \\1"),
    x
  )
  
  str_squish(x)
}

remove_public_code <- function(x) {
  str_remove(x, "^[a-z]{1,3}[0-9]{1,5}[a-z]?\\s+")
}

# Validate observed formatting and cleaning rules.
stop_refinement_tests <- tibble(
  original = c(
    "KL532Masjid Al Firdaus",
    "Ascot Hill SA1072",
    "Desa Subang Permai SA714",
    "Beringin Residence Laluan yang terlibat adalah Laluan T774",
    "KL2302 Hotel Corus BCC akan memantau perkembangan",
    "Cyberia Smart Home All inconvenience is deeply regretted"
  ),
  expected = c(
    "kl532 masjid al firdaus",
    "sa1072 ascot hill",
    "sa714 desa subang permai",
    "beringin residence",
    "kl2302 hotel corus",
    "cyberia smart home"
  )
) %>%
  mutate(
    corrected = canonical_stop_name(clean_stop_item(original)),
    passed = corrected == expected
  )

stopifnot(all(stop_refinement_tests$passed))

# Preserve original and corrected names for traceability.
refined_stop_mentions <- affected_bus_stop_mentions %>%
  mutate(
    original_stop_item = stop_item,
    cleaned_stop_item = clean_stop_item(stop_item),
    refined_stop_name = canonical_stop_name(cleaned_stop_item),
    name_changed = normalized_stop_name != refined_stop_name
  )

# Consolidate repeated mentions within the same announcement.
affected_bus_stops_unique_refined <- refined_stop_mentions %>%
  filter(!is.na(refined_stop_name), refined_stop_name != "") %>%
  group_by(representative_post_id, record_id, refined_stop_name) %>%
  summarise(
    stop_item = first(cleaned_stop_item),
    original_stop_items = list(unique(original_stop_item)),
    original_mention_ids = list(stop_mention_id),
    mention_frequency = n(),
    .groups = "drop"
  ) %>%
  mutate(affected_stop_id = row_number())


# 5. Construct GTFS stop matching dictionary ----------------

# Apply identical name standardisation to both data sources.
bus_stop_dictionary_refined <- bus_route_stops %>%
  filter(!is.na(route_code), !is.na(bus_stop_name)) %>%
  mutate(
    gtfs_full_name = canonical_stop_name(bus_stop_name),
    gtfs_public_code = str_extract(
      gtfs_full_name, public_code_pattern
    ),
    gtfs_name_only = remove_public_code(gtfs_full_name)
  ) %>%
  select(
    feed_source, route_id, route_code, stop_id,
    bus_stop_name, gtfs_full_name,
    gtfs_public_code, gtfs_name_only
  ) %>%
  distinct()

affected_stop_keys_refined <- affected_bus_stops_unique_refined %>%
  mutate(
    extracted_public_code = str_extract(
      refined_stop_name, public_code_pattern
    ),
    extracted_name_only = remove_public_code(refined_stop_name)
  )

# Reuse previously extracted route evidence.
post_bus_route_reference <- route_mapping_audit$reported_bus_routes %>%
  distinct(representative_post_id, route_code)


# 6. Match affected stops within reported bus routes --------

# Restrict candidates to stops belonging to the routes
# mentioned in each disruption announcement.
affected_stop_gtfs_candidates_refined <- affected_stop_keys_refined %>%
  inner_join(
    post_bus_route_reference,
    by = "representative_post_id",
    relationship = "many-to-many"
  ) %>%
  inner_join(
    bus_stop_dictionary_refined,
    by = "route_code",
    relationship = "many-to-many"
  ) %>%
  mutate(
    exact_code_match = coalesce(
      extracted_public_code == gtfs_public_code, FALSE
    ),
    
    exact_full_name_match = coalesce(
      refined_stop_name == gtfs_full_name, FALSE
    ),
    
    exact_name_match = coalesce(
      extracted_name_only == gtfs_name_only &
        extracted_name_only != "",
      FALSE
    ),
    
    code_conflict =
      !is.na(extracted_public_code) &
      !is.na(gtfs_public_code) &
      extracted_public_code != gtfs_public_code
  ) %>%
  filter(
    exact_code_match | exact_full_name_match | exact_name_match
  ) %>%
  mutate(
    matching_evidence = case_when(
      code_conflict ~ "Conflicting stop codes - unresolved",
      exact_code_match & exact_name_match ~ "Stop code and name match",
      exact_full_name_match ~ "Exact full name match",
      exact_code_match ~ "Stop code only - review required",
      exact_name_match ~ "Exact name match - candidate",
      TRUE ~ "Unresolved"
    )
  )


# 7. Rank and resolve GTFS stop candidates ------------------

# Prioritise name-supported matches and reject conflicting
# codes or matches supported only by a public stop code.
ranked_stop_candidates <- affected_stop_gtfs_candidates_refined %>%
  mutate(
    evidence_rank = case_when(
      code_conflict ~ 4L,
      exact_code_match & exact_name_match ~ 1L,
      exact_full_name_match ~ 1L,
      exact_name_match ~ 2L,
      exact_code_match ~ 3L,
      TRUE ~ 4L
    )
  )

best_stop_candidates <- ranked_stop_candidates %>%
  filter(evidence_rank <= 2L) %>%
  group_by(affected_stop_id) %>%
  filter(evidence_rank == min(evidence_rank)) %>%
  mutate(
    best_stop_identifier_count = n_distinct(feed_source, stop_id)
  ) %>%
  ungroup()

# Accept only uniquely resolved GTFS stop identifiers.
accepted_local_stop_matches <- best_stop_candidates %>%
  filter(best_stop_identifier_count == 1L)

localized_stop_resolution_audit <- affected_bus_stops_unique_refined %>%
  mutate(
    stop_resolution_status = case_when(
      affected_stop_id %in% accepted_local_stop_matches$affected_stop_id ~
        "Accepted localized candidate",
      
      affected_stop_id %in% best_stop_candidates$affected_stop_id ~
        "Ambiguous strongest candidates",
      
      affected_stop_id %in% ranked_stop_candidates$affected_stop_id ~
        "Insufficient matching evidence",
      
      TRUE ~ "No GTFS candidate"
    )
  )

stop_resolution_summary <- localized_stop_resolution_audit %>%
  count(stop_resolution_status, sort = TRUE)

print(stop_resolution_summary, width = Inf)


# 8. Map affected bus stops to nearby railway stations ------

# Reuse existing Karney distances instead of recalculating
# geographical proximity for every disruption announcement.
localized_spatial_reference <- bus_rail_stop_matches %>%
  group_by(
    feed_source, route_id, route_code,
    stop_id, station_code, origin
  ) %>%
  summarise(
    minimum_distance_m = min(distance_m),
    .groups = "drop"
  )

localized_bus_exposure_candidates <- accepted_local_stop_matches %>%
  inner_join(
    localized_spatial_reference,
    by = c("feed_source", "route_id", "route_code", "stop_id"),
    relationship = "many-to-many"
  ) %>%
  mutate(
    exposure_200m = minimum_distance_m <= 200,
    exposure_400m = minimum_distance_m <= 400,
    exposure_500m = minimum_distance_m <= 500,
    exposure_source = "Explicit affected stop and current GTFS proximity"
  )

# Evaluate localized exposure at all spatial thresholds.
localized_exposure_summary <- map_dfr(
  c(200, 400, 500),
  function(threshold) {
    
    connected <- localized_bus_exposure_candidates %>%
      filter(minimum_distance_m <= threshold)
    
    tibble(
      threshold_m = threshold,
      announcements = n_distinct(connected$representative_post_id),
      affected_stop_mentions = n_distinct(connected$affected_stop_id),
      rail_stations = n_distinct(connected$origin),
      announcement_station_pairs = n_distinct(
        connected$representative_post_id, connected$origin
      )
    )
  }
)

print(localized_exposure_summary, width = Inf)


# 9. Audit and validate extraction --------------------------

affected_stop_section_audit <- affected_stop_sections %>%
  summarise(
    total_announcements = n(),
    announcements_with_stop_lists = sum(n_sections > 0L),
    announcements_without_stop_lists = sum(n_sections == 0L),
    total_stop_list_sections = sum(n_sections)
  )

stop_refinement_audit <- tibble(
  raw_stop_mentions = nrow(refined_stop_mentions),
  corrected_raw_mentions = sum(refined_stop_mentions$name_changed),
  unique_stop_mentions = nrow(affected_bus_stops_unique_refined),
  accepted_stop_mentions = n_distinct(
    accepted_local_stop_matches$affected_stop_id
  )
)

refined_match_counts <- ranked_stop_candidates %>%
  filter(!code_conflict) %>%
  group_by(affected_stop_id) %>%
  summarise(
    matching_stop_identifiers = n_distinct(feed_source, stop_id),
    .groups = "drop"
  )

affected_stop_match_audit_refined <- affected_bus_stops_unique_refined %>%
  left_join(refined_match_counts, by = "affected_stop_id") %>%
  mutate(
    matching_stop_identifiers = coalesce(matching_stop_identifiers, 0L),
    
    match_status = case_when(
      matching_stop_identifiers == 0L ~ "No non-conflicting GTFS candidate",
      matching_stop_identifiers == 1L ~ "Single GTFS stop candidate",
      TRUE ~ "Multiple GTFS stop candidates"
    )
  )

affected_stop_match_summary_refined <- affected_stop_match_audit_refined %>%
  count(match_status) %>%
  mutate(percentage = round(100 * n / sum(n), 2))

print(affected_stop_section_audit, width = Inf)
print(stop_refinement_audit, width = Inf)
print(affected_stop_match_summary_refined, width = Inf)

# Validate candidate identities and geographical distances.
stopifnot(
  anyDuplicated(affected_bus_stops_unique_refined$affected_stop_id) == 0L,
  
  nrow(localized_stop_resolution_audit) ==
    nrow(affected_bus_stops_unique_refined),
  
  !any(accepted_local_stop_matches$code_conflict),
  
  all(accepted_local_stop_matches$evidence_rank <= 2L),
  
  all(accepted_local_stop_matches$best_stop_identifier_count == 1L),
  
  all(
    localized_bus_exposure_candidates$affected_stop_id %in%
      accepted_local_stop_matches$affected_stop_id
  ),
  
  all(is.finite(localized_bus_exposure_candidates$minimum_distance_m)),
  
  all(
    localized_bus_exposure_candidates$minimum_distance_m >= 0 &
      localized_bus_exposure_candidates$minimum_distance_m <= 500
  )
)

if (nrow(refined_stop_mentions) != 423L) {
  warning("Extracted stop mention count differs from expected coverage.")
}


# 10. Export localized bus disruption evidence --------------

saveRDS(
  refined_stop_mentions,
  "01_data/intermediate/disruption_affected_bus_stop_mentions_refined.rds"
)

saveRDS(
  affected_bus_stops_unique_refined,
  "01_data/intermediate/disruption_affected_bus_stops_unique_refined.rds"
)

saveRDS(
  ranked_stop_candidates,
  "01_data/intermediate/disruption_affected_stop_gtfs_candidates_refined.rds"
)

saveRDS(
  accepted_local_stop_matches,
  "01_data/intermediate/disruption_accepted_local_stop_matches.rds"
)

saveRDS(
  localized_bus_exposure_candidates,
  "01_data/intermediate/disruption_localized_bus_exposure_candidates.rds"
)

saveRDS(
  list(
    section_audit = affected_stop_section_audit,
    refinement_audit = stop_refinement_audit,
    refinement_tests = stop_refinement_tests,
    matching_audit = affected_stop_match_audit_refined,
    matching_summary = affected_stop_match_summary_refined,
    stop_resolution = localized_stop_resolution_audit,
    resolution_summary = stop_resolution_summary,
    exposure_summary = localized_exposure_summary
  ),
  "03_outputs/audit/disruption_localized_exposure_audit.rds"
)

message("Affected bus stop extraction completed.")
message("Raw stop mentions: ", nrow(refined_stop_mentions))
message("Localized exposure candidates: ", nrow(localized_bus_exposure_candidates))
