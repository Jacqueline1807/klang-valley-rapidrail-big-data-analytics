
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 23_disruption_station_entity_extraction.R
# Purpose: Extract and disambiguate railway station mentions
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)


# 1. Load reference datasets --------------------------------

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

rail_station_crosswalk_refined <- readRDS(
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

rail_network_reference <- readRDS(
  "01_data/reference/gtfs_rail_network_reference.rds"
)

# Extract entities once per announcement rather than once
# per announcement-day observation.
station_extraction_input <- event_classified %>%
  select(representative_post_id, record_id, analysis_text) %>%
  distinct()

stopifnot(
  anyDuplicated(station_extraction_input$representative_post_id) == 0L,
  !anyNA(station_extraction_input$analysis_text)
)


# 2. Construct station alias dictionary ---------------------

normalize_spatial_text <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^a-z0-9]+", " ") %>%
    str_squish()
}

# Combine ridership names, GTFS names and known variations.
station_alias_dictionary <- bind_rows(
  
  rail_station_crosswalk_refined %>%
    transmute(station_code, origin, alias = station_name),
  
  rail_network_reference %>%
    transmute(station_code, origin, alias = gtfs_station_name),
  
  rail_station_crosswalk_refined %>%
    filter(station_code == "MR10") %>%
    transmute(station_code, origin, alias = "Chowkit"),
  
  rail_station_crosswalk_refined %>%
    filter(station_code == "KJ16") %>%
    transmute(station_code, origin, alias = "Bangsar")
  
) %>%
  mutate(alias = normalize_spatial_text(alias)) %>%
  filter(!is.na(alias), alias != "") %>%
  distinct(alias, station_code, origin)

# Include both USJ7 and USJ 7 spelling variations.
usj7_reference <- station_alias_dictionary %>%
  filter(str_remove_all(alias, "\\s+") == "usj7") %>%
  distinct(station_code, origin)

stopifnot(nrow(usj7_reference) == 1L)

station_alias_dictionary <- bind_rows(
  station_alias_dictionary,
  usj7_reference %>% mutate(alias = "usj7"),
  usj7_reference %>% mutate(alias = "usj 7")
) %>%
  distinct(alias, station_code, origin) %>%
  arrange(alias, station_code)

# Identify names associated with multiple station identifiers.
station_alias_ambiguity <- station_alias_dictionary %>%
  group_by(alias) %>%
  summarise(
    candidate_stations = n_distinct(station_code),
    station_codes = paste(sort(unique(station_code)), collapse = "; "),
    .groups = "drop"
  )

stopifnot(
  setequal(
    station_alias_dictionary$station_code,
    rail_station_crosswalk_refined$station_code
  ),
  anyDuplicated(
    station_alias_dictionary[c("alias", "station_code")]
  ) == 0L
)


# 3. Extract station name occurrences -----------------------

# Prioritise longer names to prevent partial matches,
# such as Ampang being extracted instead of Ampang Park.
station_names_for_matching <- station_alias_dictionary %>%
  distinct(alias) %>%
  arrange(desc(str_length(alias)), alias) %>%
  pull(alias)

station_mention_pattern <- regex(
  paste0(
    "(?<![a-z0-9])(?:",
    paste(station_names_for_matching, collapse = "|"),
    ")(?![a-z0-9])"
  )
)

extract_station_mentions <- function(x) {
  
  x <- normalize_spatial_text(x)
  
  positions <- str_locate_all(x, station_mention_pattern)[[1]]
  
  start <- positions[, 1]
  end <- positions[, 2]
  
  # Retain surrounding text for contextual interpretation.
  preceding <- str_sub(x, pmax(1L, start - 80L), start - 1L)
  preceding[start == 1L] <- ""
  
  following <- str_sub(x, end + 1L, end + 80L)
  
  tibble(
    alias = str_sub(x, start, end),
    match_start = start,
    match_end = end,
    
    mention_context = str_sub(
      x, pmax(1L, start - 60L), end + 60L
    ),
    
    preceding_text = preceding,
    following_text = following,
    
    station_marker =
      str_detect(
        preceding,
        "\\b(?:stesen|station|lrt|mrt|monorel|monorail)\\s*$"
      ) |
      str_detect(following, "^\\s+(?:station|stesen)\\b")
  )
}

# Validate alternative station name spellings.
stopifnot(
  "usj7" %in% extract_station_mentions("Tren bergerak perlahan di USJ7")$alias,
  "usj 7" %in% extract_station_mentions("Gangguan di Stesen USJ 7")$alias
)

station_mentions_raw <- station_extraction_input %>%
  mutate(
    extracted_mentions = map(analysis_text, extract_station_mentions),
    n_station_mentions = map_int(extracted_mentions, nrow)
  )

station_mention_occurrences <- station_mentions_raw %>%
  select(representative_post_id, record_id, extracted_mentions) %>%
  unnest(extracted_mentions) %>%
  mutate(mention_id = row_number())


# 4. Recognise combined rail line references ----------------

# Distinguish coordinated Ampang and Sri Petaling line
# references from individual railway station mentions.
paired_line_names <- paste0(
  "(?:ampang\\s+(?:(?:dan|and)\\s+)?sri petaling|",
  "sri petaling\\s+(?:(?:dan|and)\\s+)?ampang)"
)

combined_line_pattern <- regex(
  paste0(
    "\\b(?:",
    "(?:(?:lrt\\s+)?laluan\\s+(?:lrt\\s+)?|lrt\\s+)",
    paired_line_names,
    "|",
    paired_line_names,
    "\\s+(?:lrt\\s+)?lines?)\\b"
  )
)

combined_line_context <- station_extraction_input %>%
  transmute(
    representative_post_id,
    
    combined_line_spans = map(
      normalize_spatial_text(analysis_text),
      ~ str_locate_all(.x, combined_line_pattern)[[1]]
    ),
    
    has_combined_line_reference = map_lgl(
      combined_line_spans, ~ nrow(.x) > 0L
    )
  )

dual_line_station_names <- c(
  "kelana jaya", "ampang", "sri petaling",
  "kajang", "putrajaya", "shah alam"
)

direction_pattern <- paste0(
  "\\b(?:menghala(?:\\s+ke)?|menuju(?:\\s+ke)?|",
  "arah(?:\\s+ke)?|hala(?:\\s+ke)?|towards?|",
  "bound for|heading(?:\\s+to)?|destination)\\s+",
  "(?:(?:stesen|station|lrt|mrt)\\s+)*$"
)


# 5. Classify contextual roles ------------------------------

# Separate station mentions from rail lines, roads,
# geographical names and travel directions.
station_mentions_contextual <- station_mention_occurrences %>%
  left_join(combined_line_context, by = "representative_post_id") %>%
  mutate(
    explicit_station_marker =
      str_detect(
        preceding_text,
        "\\b(?:stesen|station)(?:\\s+(?:lrt|mrt|monorel|monorail))?\\s*$"
      ) |
      str_detect(
        following_text,
        "^\\s+(?:(?:lrt|mrt|monorail)\\s+)?(?:station|stesen)\\b"
      ),
    
    coordinated_line_reference = pmap_lgl(
      list(match_start, match_end, combined_line_spans),
      function(start, end, spans) {
        any(start >= spans[, 1] & end <= spans[, 2])
      }
    ),
    
    explicit_line_reference =
      coordinated_line_reference |
      (
        alias %in% dual_line_station_names &
          (
            str_detect(
              preceding_text,
              "\\b(?:laluan|line)(?:\\s+(?:lrt|mrt))?\\s*$"
            ) |
              str_detect(following_text, "^\\s+lines?\\b")
          )
      ),
    
    road_reference =
      str_detect(
        preceding_text,
        "\\b(?:jalan|persiaran|lebuh|lorong|lebuhraya)\\s*$"
      ) |
      str_detect(
        following_text,
        "^\\s+(?:road|highway|street)\\b"
      ),
    
    direction_reference = str_detect(
      preceding_text, direction_pattern
    ),
    
    possible_line_reference =
      alias %in% dual_line_station_names &
      !explicit_line_reference &
      !explicit_station_marker &
      !direction_reference &
      str_detect(preceding_text, "\\b(?:lrt|mrt)\\s*$"),
    
    mention_role = case_when(
      explicit_line_reference ~ "Rail line reference",
      road_reference & !explicit_station_marker ~ "Road or geographical reference",
      possible_line_reference ~ "Possible rail line reference",
      direction_reference ~ "Destination or direction reference",
      explicit_station_marker ~ "Explicit station reference",
      station_marker ~ "Transport-associated name",
      TRUE ~ "Unmarked geographical name"
    ),
    
    # Identify the rail mode explicitly associated with a name.
    local_rail_mode = case_when(
      str_detect(
        preceding_text,
        "\\blrt(?:\\s+(?:stesen|station))?\\s*$"
      ) ~ "LRT",
      
      str_detect(
        preceding_text,
        "\\bmrt(?:\\s+(?:stesen|station))?\\s*$"
      ) ~ "MRT",
      
      str_detect(
        preceding_text,
        "\\b(?:monorel|monorail)(?:\\s+(?:stesen|station))?\\s*$"
      ) ~ "Monorail",
      
      str_detect(following_text, "^\\s+lrt\\s+station\\b") ~ "LRT",
      str_detect(following_text, "^\\s+mrt\\s+station\\b") ~ "MRT",
      
      TRUE ~ NA_character_
    )
  ) %>%
  select(-combined_line_spans)


# 6. Prepare rail line and mode evidence ---------------------

# Correct announcements referring jointly to the Ampang
# and Sri Petaling lines.
post_line_evidence_refined <- event_classified %>%
  select(
    representative_post_id,
    mentioned_rail_lines,
    transport_mode_candidate
  ) %>%
  distinct() %>%
  left_join(
    combined_line_context %>%
      select(representative_post_id, has_combined_line_reference),
    by = "representative_post_id"
  ) %>%
  mutate(
    mentioned_rail_lines_original = mentioned_rail_lines,
    
    mentioned_rail_lines = map2(
      mentioned_rail_lines,
      has_combined_line_reference,
      function(lines, combined) {
        if (isTRUE(combined)) {
          sort(unique(c(lines, "LRT_Ampang", "LRT_Sri_Petaling")))
        } else {
          lines
        }
      }
    ),
    
    n_mentioned_rail_lines = lengths(mentioned_rail_lines)
  )

# Preserve all line memberships for shared railway stations.
station_line_membership <- rail_network_reference %>%
  mutate(
    rail_mode = case_when(
      gtfs_route_id %in% c("AG", "PH", "KJ", "SA") ~ "LRT",
      gtfs_route_id %in% c("MRT", "PYL") ~ "MRT",
      gtfs_route_id == "MR" ~ "Monorail",
      TRUE ~ "Other"
    )
  ) %>%
  group_by(station_code) %>%
  summarise(
    line_membership = list(sort(unique(gtfs_route_id))),
    mode_membership = list(sort(unique(rail_mode))),
    .groups = "drop"
  )

line_to_gtfs <- c(
  LRT_Kelana_Jaya = "KJ",
  LRT_Ampang = "AG",
  LRT_Sri_Petaling = "PH",
  MRT_Kajang = "MRT",
  MRT_Putrajaya = "PYL",
  KL_Monorail = "MR"
)

# Use a single mentioned rail line as provisional context
# only when the announcement is classified as rail-related.
post_line_context <- post_line_evidence_refined %>%
  mutate(
    single_rail_line = map_chr(
      mentioned_rail_lines,
      ~ if (length(.x) == 1L) .x[1] else NA_character_
    ),
    
    post_gtfs_route = unname(line_to_gtfs[single_rail_line]),
    
    usable_line_context =
      !is.na(post_gtfs_route) &
      transport_mode_candidate == "Rail candidate"
  ) %>%
  select(
    representative_post_id, single_rail_line,
    post_gtfs_route, usable_line_context
  )

stopifnot(
  anyDuplicated(post_line_context$representative_post_id) == 0L
)


# 7. Resolve candidate station identifiers ------------------

# Expand each name occurrence into its possible station IDs.
# Ambiguous names are retained until contextual resolution.
rail_mention_candidates <- station_mention_occurrences %>%
  select(-preceding_text, -following_text) %>%
  left_join(station_alias_ambiguity, by = "alias") %>%
  left_join(
    station_alias_dictionary,
    by = "alias",
    relationship = "many-to-many"
  ) %>%
  mutate(
    mention_resolution = case_when(
      candidate_stations > 1L ~ "Ambiguous station identifier",
      station_marker ~ "Unique station candidate with marker",
      TRUE ~ "Unique geographical name candidate"
    )
  )

rail_mention_resolved <- rail_mention_candidates %>%
  left_join(
    station_mentions_contextual %>%
      select(
        mention_id, mention_role,
        explicit_station_marker, local_rail_mode
      ),
    by = "mention_id"
  ) %>%
  left_join(station_line_membership, by = "station_code") %>%
  left_join(post_line_context, by = "representative_post_id") %>%
  mutate(
    mode_compatible = map2_lgl(
      mode_membership, local_rail_mode,
      ~ is.na(.y) || .y %in% .x
    ),
    
    line_compatible = map2_lgl(
      line_membership, post_gtfs_route,
      ~ !is.na(.y) && .y %in% .x
    )
  ) %>%
  group_by(mention_id) %>%
  mutate(
    mode_candidate_count = sum(mode_compatible),
    line_candidate_count = sum(mode_compatible & line_compatible),
    
    contextual_resolution = case_when(
      mention_role == "Rail line reference" ~
        "Line reference - not station",
      
      mention_role == "Road or geographical reference" ~
        "Road reference - not confirmed station",
      
      mention_role == "Possible rail line reference" ~
        "Possible line reference - unresolved",
      
      mode_candidate_count == 0L ~ "Transport mode conflict",
      !mode_compatible ~ "Excluded by local transport mode",
      candidate_stations == 1L ~ "Unique identifier candidate",
      mode_candidate_count == 1L ~ "Resolved by local transport mode",
      
      usable_line_context &
        line_candidate_count == 1L &
        line_compatible ~ "Provisional single-line resolution",
      
      usable_line_context &
        line_candidate_count == 1L &
        !line_compatible ~ "Excluded by provisional line context",
      
      TRUE ~ "Ambiguous station identifier"
    )
  ) %>%
  ungroup()


# 8. Audit contextual extraction and resolution -------------

accepted_resolution_types <- c(
  "Unique identifier candidate",
  "Resolved by local transport mode",
  "Provisional single-line resolution"
)

# Evaluate resolution separately for each textual occurrence.
station_resolution_audit <- rail_mention_resolved %>%
  group_by(mention_id) %>%
  summarise(
    mention_role = first(mention_role),
    original_candidates = n_distinct(station_code),
    
    accepted_candidates = sum(
      contextual_resolution %in% accepted_resolution_types
    ),
    
    resolution_status = case_when(
      mention_role == "Rail line reference" ~ "Line reference",
      mention_role == "Road or geographical reference" ~ "Road reference",
      mention_role == "Possible rail line reference" ~ "Possible line reference",
      accepted_candidates == 1L ~ "Single identifier candidate",
      TRUE ~ "Unresolved identifier"
    ),
    
    .groups = "drop"
  )

station_context_summary <- station_mentions_contextual %>%
  count(mention_role, sort = TRUE) %>%
  mutate(percentage = round(100 * n / sum(n), 2))

station_resolution_summary <- station_resolution_audit %>%
  count(resolution_status, sort = TRUE)

station_dictionary_audit <- tibble(
  dictionary_relationships = nrow(station_alias_dictionary),
  unique_station_names = n_distinct(station_alias_dictionary$alias),
  covered_station_ids = n_distinct(station_alias_dictionary$station_code),
  ambiguous_names = sum(station_alias_ambiguity$candidate_stations > 1L)
)

extraction_summary <- tibble(
  total_announcements = nrow(station_mentions_raw),
  announcements_with_candidates = sum(
    station_mentions_raw$n_station_mentions > 0L
  ),
  station_occurrences = nrow(station_mention_occurrences),
  station_candidates = nrow(rail_mention_candidates),
  combined_line_announcements = sum(
    combined_line_context$has_combined_line_reference
  )
)

print(station_dictionary_audit, width = Inf)
print(extraction_summary, width = Inf)
print(station_context_summary, n = Inf)
print(station_resolution_summary, n = Inf)


# 9. Validate extraction integrity --------------------------

# Each mention can resolve to at most one station identifier.
# Unresolved candidates are preserved rather than guessed.
stopifnot(
  nrow(station_mentions_contextual) ==
    nrow(station_mention_occurrences),
  
  nrow(station_resolution_audit) ==
    nrow(station_mention_occurrences),
  
  nrow(rail_mention_resolved) ==
    nrow(rail_mention_candidates),
  
  all(station_resolution_audit$accepted_candidates <= 1L),
  
  !anyNA(rail_mention_resolved$station_code),
  
  all(
    rail_mention_resolved$station_code %in%
      rail_station_crosswalk_refined$station_code
  )
)

if (nrow(station_extraction_input) != 522L) {
  warning("Announcement coverage differs from expected 522 posts.")
}


# 10. Export geographical entity datasets -------------------

saveRDS(
  station_alias_dictionary,
  "01_data/reference/disruption_station_dictionary_refined.rds"
)

saveRDS(
  station_mentions_contextual,
  "01_data/intermediate/disruption_station_mentions_contextual_refined.rds"
)

saveRDS(
  rail_mention_resolved,
  "01_data/intermediate/disruption_station_mentions_resolved_refined.rds"
)

saveRDS(
  post_line_evidence_refined,
  "01_data/intermediate/disruption_post_line_evidence_refined.rds"
)

saveRDS(
  list(
    dictionary_audit = station_dictionary_audit,
    ambiguity = station_alias_ambiguity,
    extraction_summary = extraction_summary,
    context_summary = station_context_summary,
    resolution_summary = station_resolution_summary,
    occurrence_audit = station_resolution_audit
  ),
  "03_outputs/audit/disruption_station_refinement_audit.rds"
)

message("Railway station entity extraction completed.")
message("Station mentions: ", nrow(station_mention_occurrences))
message("Station candidates: ", nrow(rail_mention_resolved))
