
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 17_disruption_entity_extraction.R
# Purpose: Extract disruption entities using rule-based NLP
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)
library(purrr)
library(tidyr)


# 1. Load event-day candidates ------------------------------

event_day_candidates <- readRDS(
  "01_data/intermediate/disruption_event_day_candidates.rds"
)

disruption_post_mapped <- readRDS(
  "01_data/intermediate/disruption_post_mapped.rds"
)

stopifnot(
  nrow(event_day_candidates) > 0L,
  !anyNA(event_day_candidates$event_date),
  anyDuplicated(
    event_day_candidates[c("representative_post_id", "event_date")]
  ) == 0L
)


# 2. Define helper functions --------------------------------

has_value <- function(x) {
  !is.na(x) & str_trim(x) != ""
}

# Detect text patterns without case sensitivity.
detect_pattern <- function(x, pattern) {
  str_detect(x, regex(pattern, ignore_case = TRUE))
}

# Extract all matching labels from a named pattern dictionary.
# Multiple labels are retained because an announcement may
# describe several disruption types or affected rail lines.
extract_labels <- function(x, patterns) {
  
  if (!has_value(x)) {
    return(character())
  }
  
  matches <- map_lgl(
    patterns,
    ~ detect_pattern(x, .x)
  )
  
  names(patterns)[matches]
}


# 3. Define disruption category patterns --------------------

# Include Malay and English terminology used in transport
# service announcements.

disruption_patterns <- c(
  
  technical = paste0(
    "gangguan teknikal|masalah teknikal|",
    "kerosakan|technical (issue|fault|failure)|",
    "signal failure|signalling fault|",
    "masalah isyarat|gangguan isyarat|",
    "power failure|gangguan bekalan elektrik|",
    "gangguan sementara|gangguan komponen|",
    "gangguan sistem|masalah komponen|",
    "masalah sistem penggerak|platform screen door fault"
  ),
  
  maintenance = paste0(
    "penyelenggaraan|kerja baik pulih|",
    "kerja pembaikan|maintenance|repair works|",
    "engineering works|upgrading works"
  ),
  
  road_closure = paste0(
    "penutupan jalan|jalan ditutup|",
    "road closure|road closed"
  ),
  
  traffic = paste0(
    "gangguan trafik|kesesakan trafik|",
    "kesesakan lalu lintas|traffic disruption|",
    "traffic interruption|traffic congestion|",
    "heavy traffic|traffic jam"
  ),
  
  accident = paste0(
    "kemalangan|accident|collision|perlanggaran"
  ),
  
  weather = paste0(
    "banjir|hujan lebat|pokok tumbang|",
    "flood|heavy rain|fallen tree|",
    "cuaca buruk|severe weather"
  ),
  
  diversion = paste0(
    "dilencongkan|lencongan|pengalihan laluan|",
    "diverted|diversion|rerouted|rerouting"
  ),
  
  service_delay = paste0(
    "kelewatan|lewat|delayed|delays|delay in service"
  ),
  
  service_suspension = paste0(
    "perkhidmatan dihentikan|",
    "perkhidmatan tergendala|",
    "operasi dihentikan|",
    "service suspended|service suspension|",
    "service interruption|no train service"
  ),
  
  station_access = paste0(
    "\\b(?:lif|lift|lifts|elevator|escalator|eskalator)\\b|",
    "penutupan stesen|station closure|",
    "ticketing system|sistem tiket|",
    "pintu pagar automatik|fare gate"
  ),
  
  service_restoration = paste0(
    "kembali normal|beroperasi semula|",
    "pulih sepenuhnya|service restored|",
    "resumed normal|back to normal"
  ),
  
  train_withdrawal = paste0(
    "tren dibawa keluar|tren dikeluarkan|",
    "tren ditarik keluar|train taken out|",
    "train withdrawn|train removed from service"
  ),
  
  reduced_speed = paste0(
    "tren bergerak perlahan|",
    "tren bergerak dengan perlahan|",
    "kelajuan tren dikurangkan|",
    "train moving slowly|reduced speed|speed restriction"
  )
)


# 4. Define rail line patterns ------------------------------

# Recognise explicit rail line mentions in both languages.

rail_line_patterns <- c(
  
  LRT_Kelana_Jaya =
    "laluan kelana jaya|kelana jaya line|lrt kelana jaya",
  
  LRT_Ampang =
    "laluan ampang\\b|ampang line|lrt ampang\\b(?!\\s+park)",
  
  LRT_Sri_Petaling =
    "laluan sri petaling|sri petaling line|lrt sri petaling",
  
  MRT_Kajang =
    "laluan kajang|kajang line|mrt kajang",
  
  MRT_Putrajaya =
    "laluan putrajaya|putrajaya line|mrt putrajaya",
  
  KL_Monorail =
    "monorel|monorail",
  
  BRT_Sunway =
    "brt sunway|laluan brt|sunway line"
)


# 5. Define bus route extraction rules ----------------------

# Match numerical and alphanumeric route codes while
# excluding conjunctions such as "and" and "dan".

bus_code_pattern <- paste0(
  "(?:(?!(?:and|dan)\\s*\\d)",
  "[a-z]{1,3}\\s?\\d{2,4}[a-z]?|",
  "\\d{3}[a-z]?)"
)

# Require route-related context to reduce false matches
# involving dates, times and unrelated numerical values.
bus_context_pattern <- regex(
  paste0(
    "\\b(?:laluan|routes?)\\s*[:(]?\\s*",
    bus_code_pattern,
    "\\b",
    "(?:\\s*(?:,|&|/|\\bdan\\b|\\band\\b)",
    "\\s*",
    bus_code_pattern,
    "\\b)*"
  ),
  ignore_case = TRUE
)

extract_bus_routes <- function(x) {
  
  if (!has_value(x)) {
    return(character())
  }
  
  # Identify text segments containing bus route references.
  route_contexts <- str_extract_all(
    x,
    bus_context_pattern
  )[[1]]
  
  if (length(route_contexts) == 0L) {
    return(character())
  }
  
  # Extract individual route codes from matched segments.
  routes <- unlist(
    str_extract_all(
      route_contexts,
      regex(
        paste0("\\b", bus_code_pattern, "\\b"),
        ignore_case = TRUE
      )
    ),
    use.names = FALSE
  )
  
  # Standardise route codes for subsequent GTFS matching.
  routes <- str_to_upper(routes)
  routes <- str_remove_all(routes, "\\s+")
  
  sort(unique(routes))
}


# 6. Validate extraction rules -----------------------------

# Test representative examples to ensure patterns recognise
# transport entities without incorrectly extracting dates.

stopifnot(
  identical(
    extract_bus_routes("Laluan 300, 302 dan 303"),
    c("300", "302", "303")
  ),
  
  identical(
    extract_bus_routes("Routes 300, 302 and 303"),
    c("300", "302", "303")
  ),
  
  identical(
    extract_bus_routes("Gangguan perkhidmatan laluan T105"),
    "T105"
  ),
  
  identical(
    extract_bus_routes("Laluan SA07"),
    "SA07"
  ),
  
  length(
    extract_bus_routes(
      "Perkhidmatan tren setiap 10 minit pada 18 Mac 2026"
    )
  ) == 0L,
  
  "technical" %in% extract_labels(
    "Gangguan teknikal pada perkhidmatan tren",
    disruption_patterns
  ),
  
  "LRT_Kelana_Jaya" %in% extract_labels(
    "Gangguan laluan Kelana Jaya",
    rail_line_patterns
  )
)


# 7. Extract disruption entities ---------------------------

# Transform unstructured announcement text into structured,
# multi-label analytical variables.

event_classified <- event_day_candidates %>%
  mutate(
    disruption_categories = map(
      analysis_text,
      ~ extract_labels(.x, disruption_patterns)
    ),
    
    n_disruption_categories = lengths(disruption_categories),
    
    disruption_category_display = map_chr(
      disruption_categories,
      ~ paste(.x, collapse = "; ")
    ),
    
    mentioned_rail_lines = map(
      analysis_text,
      ~ extract_labels(.x, rail_line_patterns)
    ),
    
    n_mentioned_rail_lines = lengths(mentioned_rail_lines),
    
    mentioned_bus_routes = map(
      analysis_text,
      extract_bus_routes
    ),
    
    n_mentioned_bus_routes = lengths(mentioned_bus_routes)
  )


# 8. Identify transport mode evidence -----------------------

# Detect terms associated with bus operations.
bus_operation_pattern <- paste0(
  "\\b(?:bas|bus|buses)\\b|",
  "hentian bas|bus stops?|",
  "bas perantara|feeder bus|bus route"
)

# Detect terms associated with rail operations.
rail_operation_pattern <- paste0(
  "\\b(?:tren|train|trains)\\b|",
  "perkhidmatan rel|rail service|",
  "platform tren|train platform|",
  "landasan|rolling stock|tren terakhir|last train"
)

event_classified <- event_classified %>%
  mutate(
    bus_evidence =
      n_mentioned_bus_routes > 0L |
      detect_pattern(analysis_text, bus_operation_pattern),
    
    rail_evidence =
      detect_pattern(analysis_text, rail_operation_pattern) |
      (n_mentioned_rail_lines > 0L & !bus_evidence),
    
    # Preserve mixed transport evidence instead of forcing
    # each announcement into a single transport mode.
    transport_mode_candidate = case_when(
      rail_evidence & bus_evidence ~ "Mixed rail and bus evidence",
      rail_evidence ~ "Rail candidate",
      bus_evidence ~ "Bus candidate",
      TRUE ~ "Unclassified transport mode"
    )
  )


# 9. Identify announcement phases --------------------------

# Distinguish planned disruptions from restoration notices.
# These phases should not automatically be interpreted
# as equivalent active disruption events.

planned_pattern <- paste0(
  "penutupan berjadual|",
  "scheduled maintenance|planned closure|",
  "akan ditutup|will be closed|",
  "dijangka berlaku|delays are anticipated"
)

event_classified <- event_classified %>%
  mutate(
    restoration_evidence = detect_pattern(
      analysis_text,
      disruption_patterns[["service_restoration"]]
    ),
    
    planned_evidence =
      analytical_evidence %in% c(
        "Scheduled dated evidence",
        "Anticipated dated evidence"
      ) |
      detect_pattern(analysis_text, planned_pattern),
    
    announcement_phase = case_when(
      restoration_evidence & planned_evidence ~
        "Mixed phase evidence",
      
      restoration_evidence ~
        "Restoration or recovery mention",
      
      planned_evidence ~
        "Planned or anticipated",
      
      TRUE ~ "Other service report"
    )
  )


# 10. Preserve manually identified date-text conflict -------

# Record 88 contains conflicting textual and structured
# date evidence identified during manual review.
# Map its source ID to the retained representative.

record88_rep <- disruption_post_mapped %>%
  filter(record_id == 88L) %>%
  pull(representative_post_id) %>%
  unique()

stopifnot(length(record88_rep) == 1L)

event_classified <- event_classified %>%
  mutate(
    date_text_conflict =
      representative_post_id %in% record88_rep
  )

date_text_conflict_review <- event_classified %>%
  filter(date_text_conflict) %>%
  select(
    record_id,
    event_date,
    parsed_verified_post_date,
    date_text_conflict,
    analysis_text
  )


# 11. Summarise entity extraction --------------------------

extraction_coverage <- event_classified %>%
  summarise(
    total_observations = n(),
    
    with_category = sum(n_disruption_categories > 0L),
    without_category = sum(n_disruption_categories == 0L),
    multiple_categories = sum(n_disruption_categories > 1L),
    
    category_coverage = round(
      100 * mean(n_disruption_categories > 0L), 2
    ),
    
    with_rail_line = sum(n_mentioned_rail_lines > 0L),
    with_bus_route = sum(n_mentioned_bus_routes > 0L)
  )

# Calculate frequencies of extracted disruption categories.
disruption_category_summary <- event_classified %>%
  select(disruption_categories) %>%
  unnest_longer(disruption_categories) %>%
  count(disruption_categories, sort = TRUE)

# Calculate frequencies of extracted rail line mentions.
rail_line_summary <- event_classified %>%
  select(mentioned_rail_lines) %>%
  unnest_longer(mentioned_rail_lines) %>%
  count(mentioned_rail_lines, sort = TRUE)

# Calculate frequencies of extracted bus route mentions.
bus_route_summary <- event_classified %>%
  select(mentioned_bus_routes) %>%
  unnest_longer(mentioned_bus_routes) %>%
  count(mentioned_bus_routes, sort = TRUE)

transport_mode_summary <- event_classified %>%
  count(transport_mode_candidate, sort = TRUE)

announcement_phase_summary <- event_classified %>%
  count(announcement_phase, sort = TRUE)

print(extraction_coverage, width = Inf)
print(disruption_category_summary, n = Inf)
print(rail_line_summary, n = Inf)
print(bus_route_summary, n = Inf)
print(transport_mode_summary, n = Inf)
print(announcement_phase_summary, n = Inf)


# 12. Identify unresolved extraction gaps -------------------

# Preserve announcements without recognised categories
# or transport modes for subsequent investigation.

extraction_gap_sample <- event_classified %>%
  filter(
    transport_mode_candidate == "Unclassified transport mode" |
      n_disruption_categories == 0L
  ) %>%
  distinct(representative_post_id, .keep_all = TRUE) %>%
  transmute(
    record_id,
    transport_mode_candidate,
    disruption_category_display,
    text_preview = str_sub(analysis_text, 1, 450)
  )

# Check for incorrectly extracted conjunctions.
invalid_route_candidates <- bus_route_summary %>%
  filter(
    str_detect(mentioned_bus_routes, "^(AND|DAN)")
  )


# 13. Validate classified dataset --------------------------

# Entity extraction must not remove or duplicate any
# announcement-day observations.

stopifnot(
  nrow(event_classified) == nrow(event_day_candidates),
  
  anyDuplicated(
    event_classified[c("representative_post_id", "event_date")]
  ) == 0L,
  
  identical(
    event_classified$representative_post_id,
    event_day_candidates$representative_post_id
  ),
  
  identical(
    event_classified$event_date,
    event_day_candidates$event_date
  ),
  
  identical(
    event_classified$analysis_text,
    event_day_candidates$analysis_text
  ),
  
  nrow(invalid_route_candidates) == 0L
)

# Compare the number of event-day observations with
# the expected dataset coverage.
if (nrow(event_classified) != 534L) {
  warning("Event-day count differs from the expected 534 observations.")
}


# 14. Export classified disruption dataset -----------------

saveRDS(
  event_classified,
  "01_data/intermediate/disruption_event_classified_refined.rds"
)


# 15. Save entity extraction audit -------------------------

saveRDS(
  list(
    disruption_patterns = disruption_patterns,
    rail_line_patterns = rail_line_patterns,
    bus_code_pattern = bus_code_pattern,
    extraction_coverage = extraction_coverage,
    category_summary = disruption_category_summary,
    rail_line_summary = rail_line_summary,
    bus_route_summary = bus_route_summary,
    transport_mode_summary = transport_mode_summary,
    announcement_phase_summary = announcement_phase_summary,
    extraction_gaps = extraction_gap_sample,
    invalid_route_candidates = invalid_route_candidates,
    date_text_conflicts = date_text_conflict_review
  ),
  "03_outputs/audit/disruption_entity_extraction_audit.rds"
)

message("Disruption entity extraction completed.")
message("Classified event-day records: ", nrow(event_classified))
message("Disruption categories defined: ", length(disruption_patterns))