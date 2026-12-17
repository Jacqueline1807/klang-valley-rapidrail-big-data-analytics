
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 12_disruption_deduplication.R
# Purpose: Identify and resolve duplicate disruption posts
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)
library(purrr)


# 1. Load normalised disruption dataset ---------------------

disruption_normalized <- readRDS(
  "01_data/intermediate/disruption_text_url_normalized.rds"
)

stopifnot(
  nrow(disruption_normalized) == 1566L,
  !anyNA(disruption_normalized$record_id),
  anyDuplicated(disruption_normalized$record_id) == 0L
)


# 2. Define helper functions --------------------------------

# Identify non-missing and non-empty values.
has_value <- function(x) {
  !is.na(x) & str_trim(x) != ""
}

# Convert date lists into consistent comparison strings.
date_signature <- function(x) {
  if (length(x) == 0L) {
    return(NA_character_)
  }
  
  paste(
    format(sort(unique(x)), "%Y-%m-%d"),
    collapse = "; "
  )
}

# Compare two values only when both are available.
compare_values <- function(x, y) {
  if_else(has_value(x) & has_value(y), x == y, NA)
}


# 3. Prepare duplicate comparison fields --------------------

disruption_dedup <- disruption_normalized %>%
  mutate(
    # Create publication and event date comparison keys.
    post_date_key = map_chr(
      parsed_verified_post_date,
      date_signature
    ),
    
    event_date_key = map_chr(
      parsed_verified_event_date,
      date_signature
    ),
    
    # Identify manually confirmed duplicate records.
    manual_duplicate_flag =
      verification_status == "Confirmed duplicate",
    
    # Convert valid numerical duplicate references into IDs.
    manual_target_id = suppressWarnings(
      as.integer(
        if_else(
          str_detect(str_trim(duplicate_of_record_id), "^\\d+$"),
          str_trim(duplicate_of_record_id),
          NA_character_
        )
      )
    ),
    
    # Flag records that may refer to multiple announcements
    # or contain conflicting date evidence.
    ambiguous_post =
      n_post_dates > 1L |
      n_analysis_urls > 1L |
      date_evidence_conflict
  )


# 4. Validate manual duplicate references -------------------

# Create a lookup table containing target record evidence.
duplicate_target_lookup <- disruption_dedup %>%
  transmute(
    manual_target_id = record_id,
    target_exists = TRUE,
    target_relevance = relevance_status,
    target_status = verification_status,
    target_text = analysis_text,
    target_url = analysis_url_single,
    target_post_date = post_date_key,
    target_event_date = event_date_key
  )

# Compare manually identified duplicates against their targets.
manual_duplicate_audit <- disruption_dedup %>%
  filter(
    manual_duplicate_flag |
      has_value(duplicate_of_record_id)
  ) %>%
  left_join(duplicate_target_lookup, by = "manual_target_id") %>%
  mutate(
    reference_status = case_when(
      !has_value(duplicate_of_record_id) ~ "No explicit reference",
      is.na(manual_target_id) ~ "Non-numeric reference",
      manual_target_id == record_id ~ "Self-reference",
      is.na(target_exists) ~ "Target not found",
      TRUE ~ "Valid target ID"
    ),
    
    # Evaluate supporting evidence for duplicate references.
    same_text = compare_values(analysis_text, target_text),
    same_url = compare_values(analysis_url_single, target_url),
    same_post_date = compare_values(post_date_key, target_post_date),
    same_event_date = compare_values(event_date_key, target_event_date)
  )

manual_reference_summary <- manual_duplicate_audit %>%
  count(verification_status, reference_status, sort = TRUE)

manual_reference_evidence <- manual_duplicate_audit %>%
  filter(reference_status == "Valid target ID") %>%
  summarise(
    valid_references = n(),
    matching_text = sum(same_text, na.rm = TRUE),
    matching_url = sum(same_url, na.rm = TRUE),
    matching_post_date = sum(same_post_date, na.rm = TRUE),
    different_post_date = sum(same_post_date == FALSE, na.rm = TRUE),
    different_event_date = sum(same_event_date == FALSE, na.rm = TRUE),
    target_also_duplicate = sum(
      target_status == "Confirmed duplicate",
      na.rm = TRUE
    )
  )

print(manual_reference_summary, n = Inf)
print(manual_reference_evidence, width = Inf)


# 5. Identify URL-based duplicate groups --------------------

# Restrict URL matching to recognised Facebook post formats.
post_url_pattern <- paste0(
  "^https://facebook\\.com/",
  "(?:share/p/[^/?#]+|",
  "[^?#]*/posts/[^/?#]+|",
  "permalink\\.php\\?|",
  "story\\.php\\?)"
)

# Identify repeated post URLs.
url_duplicate_records <- disruption_dedup %>%
  filter(
    has_value(analysis_url_single),
    str_detect(analysis_url_single, post_url_pattern)
  ) %>%
  group_by(analysis_url_single) %>%
  filter(n() > 1L) %>%
  ungroup()

# Evaluate consistency of text, dates and relevance within
# each repeated URL group.
url_duplicate_groups <- url_duplicate_records %>%
  group_by(analysis_url_single) %>%
  summarise(
    group_size = n(),
    unique_texts = n_distinct(analysis_text, na.rm = TRUE),
    unique_post_dates = n_distinct(post_date_key, na.rm = TRUE),
    unique_event_dates = n_distinct(event_date_key, na.rm = TRUE),
    missing_post_dates = sum(is.na(post_date_key)),
    missing_event_dates = sum(is.na(event_date_key)),
    
    relevance_conflict =
      any(relevance_status == "Relevant", na.rm = TRUE) &
      any(relevance_status == "Irrelevant", na.rm = TRUE),
    
    ambiguous_records = sum(ambiguous_post),
    non_duplicate_records = sum(!manual_duplicate_flag),
    record_ids = paste(record_id, collapse = ", "),
    .groups = "drop"
  ) %>%
  mutate(
    group_assessment = case_when(
      ambiguous_records > 0L ~ "Ambiguous post evidence",
      unique_post_dates > 1L ~ "Conflicting post dates",
      unique_event_dates > 1L ~ "Different event date evidence",
      relevance_conflict ~ "Conflicting relevance",
      unique_texts > 1L ~ "Same URL with different text",
      
      missing_post_dates > 0L |
        missing_event_dates > 0L ~ "Same URL with incomplete dates",
      
      non_duplicate_records == 0L ~ "All records labelled duplicate",
      
      unique_texts == 1L &
        unique_post_dates == 1L &
        unique_event_dates == 1L ~ "Strong duplicate candidate",
      
      TRUE ~ "Other unresolved group"
    )
  )

url_group_summary <- url_duplicate_groups %>%
  group_by(group_assessment) %>%
  summarise(
    duplicate_groups = n(),
    source_records = sum(group_size),
    potential_redundant_records = sum(group_size - 1L),
    .groups = "drop"
  )

print(url_group_summary, n = Inf, width = Inf)


# 6. Identify matching text and publication dates -----------

# These groups are retained for review because identical text
# and dates do not necessarily establish identical posts.
text_date_duplicate_groups <- disruption_dedup %>%
  filter(
    has_value(analysis_text),
    has_value(post_date_key),
    n_post_dates == 1L,
    !ambiguous_post
  ) %>%
  group_by(analysis_text, post_date_key) %>%
  filter(n() > 1L) %>%
  summarise(
    group_size = n(),
    unique_urls = n_distinct(analysis_url_single, na.rm = TRUE),
    unique_event_dates = n_distinct(event_date_key, na.rm = TRUE),
    confirmed_duplicate_labels = sum(manual_duplicate_flag),
    record_ids = paste(record_id, collapse = ", "),
    .groups = "drop"
  )

text_date_group_summary <- text_date_duplicate_groups %>%
  group_by(unique_urls) %>%
  summarise(
    duplicate_candidate_groups = n(),
    source_records = sum(group_size),
    potential_redundant_records = sum(group_size - 1L),
    .groups = "drop"
  )

print(text_date_group_summary, n = Inf, width = Inf)

# Save duplicate detection evidence before resolving groups.
saveRDS(
  list(
    working_data = disruption_dedup,
    manual_references = manual_duplicate_audit,
    manual_reference_summary = manual_reference_summary,
    manual_reference_evidence = manual_reference_evidence,
    url_groups = url_duplicate_groups,
    url_summary = url_group_summary,
    text_date_groups = text_date_duplicate_groups,
    text_date_summary = text_date_group_summary
  ),
  "03_outputs/audit/disruption_duplicate_detection_audit.rds"
)


# 7. Select representatives for strong URL groups -----------

# Only groups with consistent supporting evidence qualify
# for automatic URL-based duplicate resolution.
strong_url_groups <- url_duplicate_groups %>%
  filter(group_assessment == "Strong duplicate candidate")

# Prefer non-duplicate records with classified relevance,
# verified status and complete analytical text.
url_post_mapping <- disruption_dedup %>%
  semi_join(strong_url_groups, by = "analysis_url_single") %>%
  group_by(analysis_url_single) %>%
  arrange(
    manual_duplicate_flag,
    desc(relevance_status %in% c("Relevant", "Irrelevant")),
    desc(verification_status == "Verified"),
    desc(analysis_text_source == "Verified full text"),
    desc(analysis_text_length),
    record_id,
    .by_group = TRUE
  ) %>%
  mutate(url_rep_id = first(record_id)) %>%
  ungroup() %>%
  select(record_id, url_rep_id)

url_mapping_summary <- url_post_mapping %>%
  summarise(
    mapped_records = n(),
    representative_posts = n_distinct(url_rep_id),
    redundant_records = sum(record_id != url_rep_id)
  )

print(url_mapping_summary, width = Inf)


# 8. Evaluate additional manual duplicate links -------------

# Determine each record's preliminary representative.
preliminary_post_lookup <- disruption_dedup %>%
  select(record_id, relevance_status, ambiguous_post) %>%
  left_join(url_post_mapping, by = "record_id") %>%
  mutate(
    preliminary_rep_id = coalesce(url_rep_id, record_id)
  )

# Identify the representative associated with each target.
target_rep_lookup <- preliminary_post_lookup %>%
  transmute(
    manual_target_id = record_id,
    target_rep_id = preliminary_rep_id,
    target_ambiguous = ambiguous_post
  )

# Retrieve the relevance classification of representatives.
rep_relevance_lookup <- disruption_dedup %>%
  transmute(
    target_rep_id = record_id,
    representative_relevance = relevance_status
  )

# Accept additional manual links only when supporting
# evidence is consistent and no conflicting mapping exists.
manual_link_review <- manual_duplicate_audit %>%
  left_join(url_post_mapping, by = "record_id") %>%
  left_join(target_rep_lookup, by = "manual_target_id") %>%
  left_join(rep_relevance_lookup, by = "target_rep_id") %>%
  mutate(
    manual_link_decision = case_when(
      
      !coalesce(manual_duplicate_flag, FALSE) ~
        "Not labelled confirmed duplicate",
      
      reference_status != "Valid target ID" ~
        "Unresolved reference",
      
      ambiguous_post | coalesce(target_ambiguous, FALSE) ~
        "Ambiguous source or target",
      
      !is.na(url_rep_id) & url_rep_id == target_rep_id ~
        "Already resolved by URL",
      
      !is.na(url_rep_id) & url_rep_id != target_rep_id ~
        "Conflicting representative link",
      
      relevance_status == "Relevant" &
        representative_relevance == "Irrelevant" ~
        "Conflicting relevance",
      
      relevance_status == "Irrelevant" &
        representative_relevance == "Relevant" ~
        "Conflicting relevance",
      
      target_status %in% c("Verified", "Pending") &
        coalesce(same_text, FALSE) &
        coalesce(same_post_date, FALSE) &
        coalesce(same_event_date, FALSE) ~
        "Additional supported manual link",
      
      TRUE ~ "Insufficient supporting evidence"
    )
  )

manual_link_summary <- manual_link_review %>%
  count(manual_link_decision, sort = TRUE)

print(manual_link_summary, n = Inf)

# Extract supported manual duplicate mappings.
additional_manual_mapping <- manual_link_review %>%
  filter(
    manual_link_decision == "Additional supported manual link"
  ) %>%
  transmute(
    record_id,
    manual_rep_id = target_rep_id
  )


# 9. Construct the final representative mapping -------------

# Every source record receives a representative identifier.
# Unresolved records retain their own identifiers.
post_mapping <- disruption_dedup %>%
  select(
    record_id,
    relevance_status,
    verification_status,
    manual_duplicate_flag,
    ambiguous_post
  ) %>%
  left_join(url_post_mapping, by = "record_id") %>%
  left_join(additional_manual_mapping, by = "record_id") %>%
  mutate(
    representative_post_id = coalesce(
      url_rep_id,
      manual_rep_id,
      record_id
    ),
    
    post_resolution = case_when(
      !is.na(url_rep_id) &
        record_id != representative_post_id ~
        "Resolved URL duplicate",
      
      !is.na(manual_rep_id) &
        record_id != representative_post_id ~
        "Resolved manual duplicate",
      
      ambiguous_post ~
        "Unresolved multiple-post evidence",
      
      manual_duplicate_flag &
        record_id == representative_post_id ~
        "Unresolved manual duplicate",
      
      !is.na(url_rep_id) &
        record_id == representative_post_id ~
        "URL group representative",
      
      TRUE ~ "Retained individual record"
    )
  )


# 10. Validate representative mappings ----------------------

# Ensure all source records are represented exactly once.
stopifnot(
  nrow(post_mapping) == 1566L,
  anyDuplicated(post_mapping$record_id) == 0L,
  identical(post_mapping$record_id, disruption_normalized$record_id),
  !anyNA(post_mapping$representative_post_id),
  all(post_mapping$representative_post_id %in% post_mapping$record_id)
)

# Representatives must point to themselves.
# This prevents circular or unresolved chained mappings.
representative_index <- match(
  post_mapping$representative_post_id,
  post_mapping$record_id
)

stopifnot(
  all(
    post_mapping$representative_post_id ==
      post_mapping$representative_post_id[representative_index]
  )
)


# 11. Summarise duplicate resolution ------------------------

post_resolution_summary <- post_mapping %>%
  count(post_resolution, sort = TRUE)

post_dedup_audit <- post_mapping %>%
  summarise(
    original_records = n(),
    retained_representatives = n_distinct(representative_post_id),
    
    resolved_redundant_records = sum(
      record_id != representative_post_id
    ),
    
    unresolved_manual_duplicates = sum(
      post_resolution == "Unresolved manual duplicate"
    ),
    
    unresolved_multiple_posts = sum(
      post_resolution == "Unresolved multiple-post evidence"
    ),
    
    reduction_percentage = round(
      100 * mean(record_id != representative_post_id),
      2
    )
  )

print(post_resolution_summary, n = Inf)
print(post_dedup_audit, width = Inf)


# 12. Construct the post-level working dataset ---------------

# Attach representative mappings to every source record.
disruption_post_mapped <- disruption_dedup %>%
  left_join(
    post_mapping %>%
      select(record_id, representative_post_id, post_resolution),
    by = "record_id"
  )

# Count how many source records belong to each representative.
post_group_sizes <- post_mapping %>%
  count(
    representative_post_id,
    name = "source_record_count"
  )

# Retain one representative record per resolved post group.
disruption_posts <- disruption_post_mapped %>%
  filter(record_id == representative_post_id) %>%
  left_join(post_group_sizes, by = "representative_post_id")

# Validate the reduced dataset and preserve full traceability.
stopifnot(
  nrow(disruption_post_mapped) == 1566L,
  anyDuplicated(disruption_posts$representative_post_id) == 0L,
  sum(disruption_posts$source_record_count) == 1566L,
  nrow(disruption_posts) == n_distinct(post_mapping$representative_post_id)
)

# Examine relevance and verification statuses after deduplication.
post_status_summary <- disruption_posts %>%
  count(relevance_status, verification_status, sort = TRUE)

print(post_status_summary, n = Inf)


# 13. Export datasets and resolution audit -------------------

# Preserve all source records and representative mappings.
saveRDS(
  disruption_post_mapped,
  "01_data/intermediate/disruption_post_mapped.rds"
)

# Save the reduced post-level dataset for further analysis.
saveRDS(
  disruption_posts,
  "01_data/intermediate/disruption_posts_deduplicated.rds"
)

# Preserve supporting evidence and resolution decisions.
saveRDS(
  list(
    mapping = post_mapping,
    url_mapping = url_post_mapping,
    url_mapping_summary = url_mapping_summary,
    manual_link_review = manual_link_review,
    manual_link_summary = manual_link_summary,
    resolution_summary = post_resolution_summary,
    deduplication_audit = post_dedup_audit,
    post_status_summary = post_status_summary
  ),
  "03_outputs/audit/disruption_post_resolution_audit.rds"
)

message("Disruption deduplication completed.")
message("Source records: ", nrow(disruption_post_mapped))
message("Representative records: ", nrow(disruption_posts))
message(
  "Resolved redundant records: ",
  nrow(disruption_post_mapped) - nrow(disruption_posts)
)
