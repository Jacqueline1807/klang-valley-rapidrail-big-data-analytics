
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 13_disruption_evidence_screening.R
# Purpose: Screen disruption evidence and expand event dates
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)


# 1. Load deduplicated disruption datasets -------------------

disruption_posts <- readRDS(
  "01_data/intermediate/disruption_posts_deduplicated.rds"
)

disruption_post_mapped <- readRDS(
  "01_data/intermediate/disruption_post_mapped.rds"
)

# Validate source records and representative identifiers.
stopifnot(
  nrow(disruption_post_mapped) == 1566L,
  nrow(disruption_posts) == 1107L,
  anyDuplicated(disruption_post_mapped$record_id) == 0L,
  anyDuplicated(disruption_posts$representative_post_id) == 0L,
  sum(disruption_posts$source_record_count) == 1566L,
  setequal(
    disruption_post_mapped$representative_post_id,
    disruption_posts$representative_post_id
  )
)


# 2. Identify manually reviewed special cases ---------------

# Map manually identified announcement types to their
# representative IDs after duplicate resolution.

retrospective_rep_ids <- disruption_post_mapped %>%
  filter(record_id %in% c(104L, 108L)) %>%
  pull(representative_post_id) %>%
  unique()

scheduled_rep_ids <- disruption_post_mapped %>%
  filter(record_id %in% c(173L, 276L, 793L)) %>%
  pull(representative_post_id) %>%
  unique()

anticipated_rep_ids <- disruption_post_mapped %>%
  filter(record_id == 1138L) %>%
  pull(representative_post_id) %>%
  unique()


# 3. Classify analytical evidence ---------------------------

# Evaluate relevance, verification status, duplicate status,
# date availability and ambiguity before event-level analysis.

disruption_screened <- disruption_posts %>%
  mutate(
    analytical_evidence = case_when(
      
      relevance_status == "Irrelevant" ~
        "Irrelevant",
      
      manual_duplicate_flag ~
        "Unresolved duplicate",
      
      relevance_status == "Uncertain" ~
        "Uncertain relevance",
      
      is.na(relevance_status) ~
        "Unclassified relevance",
      
      verification_status == "Not found" ~
        "Unresolved source",
      
      verification_status == "Multiple matches" ~
        "Unresolved candidate matches",
      
      date_evidence_conflict ~
        "Conflicting date evidence",
      
      ambiguous_post ~
        "Unresolved multiple-post evidence",
      
      # Retrospective summaries are preserved separately.
      representative_post_id %in% retrospective_rep_ids ~
        "Retrospective evidence",
      
      # Verified announcements about scheduled disruptions.
      relevance_status == "Relevant" &
        verification_status == "Verified" &
        representative_post_id %in% scheduled_rep_ids ~
        "Scheduled dated evidence",
      
      # Verified announcements about anticipated disruptions.
      relevance_status == "Relevant" &
        verification_status == "Verified" &
        representative_post_id %in% anticipated_rep_ids ~
        "Anticipated dated evidence",
      
      # Verified relevant posts with a single event date.
      relevance_status == "Relevant" &
        verification_status == "Verified" &
        n_event_dates == 1L ~
        "Primary dated evidence",
      
      # Relevant pending records with a single event date
      # and a single analytical URL.
      relevance_status == "Relevant" &
        verification_status == "Pending" &
        n_event_dates == 1L &
        n_analysis_urls == 1L ~
        "Secondary dated evidence",
      
      TRUE ~ "Other unresolved evidence"
    )
  )

# Summarise the distribution of analytical evidence.
analytical_evidence_summary <- disruption_screened %>%
  count(analytical_evidence, sort = TRUE)

print(analytical_evidence_summary, n = Inf)


# 4. Define eligible evidence categories --------------------

# Retain sufficiently dated evidence for further analysis.
# Primary and secondary evidence remain distinguishable.

eligible_evidence_types <- c(
  "Primary dated evidence",
  "Scheduled dated evidence",
  "Anticipated dated evidence",
  "Secondary dated evidence"
)

eligible_posts <- disruption_screened %>%
  filter(analytical_evidence %in% eligible_evidence_types)

# Every eligible announcement must have an event date.
stopifnot(
  all(eligible_posts$n_event_dates > 0L)
)


# 5. Expand announcements into event-day observations -------

# Convert event-date lists into individual daily records.
# An announcement covering multiple event dates produces
# one observation for each recorded date.

event_day_candidates <- eligible_posts %>%
  select(
    representative_post_id,
    record_id,
    source_record_count,
    search_year,
    relevance_status,
    verification_status,
    analytical_evidence,
    parsed_verified_post_date,
    parsed_verified_event_date,
    analysis_text,
    analysis_text_source,
    analysis_url_single
  ) %>%
  unnest_longer(
    parsed_verified_event_date,
    values_to = "event_date"
  ) %>%
  mutate(
    # Identify dates within the study years.
    within_study_period =
      event_date >= as.Date("2023-01-01") &
      event_date <= as.Date("2026-12-31"),
    
    # Preserve differences in verification confidence.
    verification_tier = case_when(
      analytical_evidence == "Secondary dated evidence" ~
        "Secondary",
      TRUE ~ "Primary"
    )
  ) %>%
  
  # Prevent repeated observations for the same post and date.
  distinct(
    representative_post_id,
    event_date,
    .keep_all = TRUE
  ) %>%
  arrange(event_date, representative_post_id)


# 6. Summarise event-day observations -----------------------

# Evaluate the number of representative announcements,
# event-day observations and distinct calendar dates.

event_day_summary <- event_day_candidates %>%
  group_by(analytical_evidence) %>%
  summarise(
    representative_records = n_distinct(representative_post_id),
    event_day_observations = n(),
    unique_calendar_dates = n_distinct(event_date),
    .groups = "drop"
  )

# Examine annual coverage by verification confidence.
event_year_summary <- event_day_candidates %>%
  mutate(event_year = format(event_date, "%Y")) %>%
  group_by(event_year, verification_tier) %>%
  summarise(
    representative_records = n_distinct(representative_post_id),
    event_day_observations = n(),
    unique_calendar_dates = n_distinct(event_date),
    .groups = "drop"
  )

print(event_day_summary, n = Inf, width = Inf)
print(event_year_summary, n = Inf, width = Inf)


# 7. Preserve excluded and unresolved evidence --------------

# Retain records that do not currently satisfy the
# analytical eligibility requirements.
disruption_unresolved <- disruption_screened %>%
  filter(
    !analytical_evidence %in% eligible_evidence_types,
    analytical_evidence != "Irrelevant"
  )

# Preserve retrospective summaries for separate analysis.
retrospective_records <- disruption_screened %>%
  filter(analytical_evidence == "Retrospective evidence")

# Retain irrelevant announcements for auditing.
disruption_irrelevant <- disruption_screened %>%
  filter(analytical_evidence == "Irrelevant")

# Identify event dates outside the study years.
out_of_period_events <- event_day_candidates %>%
  filter(!within_study_period)


# 8. Validate screening integrity ---------------------------

# Account for every representative record after screening.
screening_integrity <- tibble(
  original_representatives = nrow(disruption_posts),
  eligible_representatives = nrow(eligible_posts),
  unresolved_representatives = nrow(disruption_unresolved),
  irrelevant_representatives = nrow(disruption_irrelevant)
)

print(screening_integrity, width = Inf)

stopifnot(
  nrow(disruption_screened) == nrow(disruption_posts),
  
  screening_integrity$original_representatives ==
    screening_integrity$eligible_representatives +
    screening_integrity$unresolved_representatives +
    screening_integrity$irrelevant_representatives,
  
  !anyNA(event_day_candidates$event_date),
  
  anyDuplicated(
    event_day_candidates[
      c("representative_post_id", "event_date")
    ]
  ) == 0L,
  
  setequal(
    eligible_posts$representative_post_id,
    event_day_candidates$representative_post_id
  )
)


# 9. Export screened disruption datasets --------------------

# Preserve all representative records and evidence categories.
saveRDS(
  disruption_screened,
  "01_data/intermediate/disruption_analytical_screened.rds"
)

# Save event-day candidates for disruption entity extraction.
saveRDS(
  event_day_candidates,
  "01_data/intermediate/disruption_event_day_candidates.rds"
)


# 10. Save analytical screening audit -----------------------

saveRDS(
  list(
    unresolved = disruption_unresolved,
    retrospective = retrospective_records,
    irrelevant = disruption_irrelevant,
    out_of_period_events = out_of_period_events,
    evidence_summary = analytical_evidence_summary,
    event_day_summary = event_day_summary,
    annual_summary = event_year_summary,
    integrity = screening_integrity
  ),
  "03_outputs/audit/disruption_analytical_screening_audit.rds"
)

message("Disruption evidence screening completed.")
message("Representative records: ", nrow(disruption_screened))
message("Eligible announcements: ", nrow(eligible_posts))
message("Event-day observations: ", nrow(event_day_candidates))
