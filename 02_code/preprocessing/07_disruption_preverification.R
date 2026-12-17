
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 07_disruption_preverification.R
# Purpose: Prepare disruption reports for manual verification
# ============================================================


# 1. Load required packages ----------------------------------

# dplyr performs data transformation and aggregation.
# stringr handles text cleaning and regular expressions.
# purrr applies functions to extracted date lists.

library(dplyr)
library(stringr)
library(purrr)


# 2. Load the combined raw dataset ---------------------------

# Import the intermediate dataset produced during ingestion.

disruption_raw <- readRDS(
  file.path(
    "01_data",
    "intermediate",
    "disruption_raw.rds"
  )
)

# Verify the original collection size and record identifiers.

stopifnot(
  nrow(disruption_raw) == 1566L,
  anyDuplicated(disruption_raw$record_id) == 0
)


# 3. Clean and normalise text --------------------------------

# Create new text columns instead of overwriting the original
# collected text. This preserves the raw evidence.

disruption_clean <- disruption_raw %>%
  mutate(
    
    text_clean = text,
    
    # Remove invisible Unicode characters introduced
    # during Facebook data collection.
    
    text_clean = str_replace_all(
      text_clean,
      "[\u200B-\u200D\uFEFF\u00AD\u034F\u2060]",
      ""
    ),
    
    # Identify posts that may be incomplete because
    # their full Facebook text was not expanded.
    
    is_truncated = str_detect(
      text_clean,
      regex(
        "See more|Lihat seterusnya",
        ignore_case = TRUE
      )
    ),
    
    # Remove Facebook interface labels appearing
    # at the end of the collected announcement.
    
    text_clean = str_remove(
      text_clean,
      regex(
        "(See more|See less|Lihat seterusnya|Lihat kurang)\\s*$",
        ignore_case = TRUE
      )
    ),
    
    # Remove unnecessary spaces and line breaks.
    
    text_clean = str_squish(text_clean),
    
    # Convert text to lowercase for consistent keyword
    # detection and preliminary duplicate matching.
    
    text_normalised = str_to_lower(text_clean)
    
  )


# 4. Inspect text-cleaning results ---------------------------

# Compare repeated text before and after normalisation.
# These are repeated-text indicators, not confirmed
# duplicate announcements.

text_cleaning_summary <- disruption_clean %>%
  summarise(
    total_records = n(),
    
    raw_duplicates = sum(duplicated(text)),
    
    normalised_duplicates = sum(
      duplicated(text_normalised)
    ),
    
    unique_normalised_text = n_distinct(
      text_normalised
    ),
    
    empty_cleaned_text = sum(
      is.na(text_clean) | text_clean == ""
    )
  )

print(text_cleaning_summary, width = Inf)


# 5. Identify potential date recovery candidates -------------

# Group identical normalised text within the same search year.
#
# Some repeated announcements may have a collected date
# in one record but a missing date in another record.

duplicate_date_check <- disruption_clean %>%
  group_by(search_year, text_normalised) %>%
  summarise(
    
    total_records = n(),
    
    dated_records = sum(
      !is.na(date) & str_trim(date) != ""
    ),
    
    undated_records =
      total_records - dated_records,
    
    distinct_dates = n_distinct(
      date[!is.na(date) & str_trim(date) != ""]
    ),
    
    .groups = "drop"
    
  )

# Identify groups containing dated and undated records
# with only one distinct collected date.
#
# These are potential recovery candidates only.
# Dates are not automatically assigned at this stage.

date_recovery_candidates <- duplicate_date_check %>%
  filter(
    dated_records > 0,
    undated_records > 0,
    distinct_dates == 1
  )

# Summarise potential date recovery opportunities.

date_recovery_summary <- date_recovery_candidates %>%
  group_by(search_year) %>%
  summarise(
    matching_groups = n(),
    
    potentially_recoverable_records =
      sum(undated_records),
    
    .groups = "drop"
  )

print(date_recovery_summary)


# 6. Define preliminary keyword dictionaries -----------------

# Rail-related keywords identify announcements that
# potentially refer to railway services or rail lines.
#
# Word boundaries prevent short keywords such as MRT
# and LRT from matching unrelated longer words.

rail_pattern <- paste(
  c(
    "\\blrt\\b",
    "\\bmrt\\b",
    "monorel",
    "monorail",
    "tren",
    "\\btrain\\b",
    "rail",
    "kelana jaya",
    "ampang",
    "sri petaling",
    "kajang",
    "putrajaya",
    "shah alam"
  ),
  collapse = "|"
)

# Disruption-related keywords identify possible service
# delays, interruptions, technical faults and closures.
#
# Both Malay and English expressions are retained
# because Rapid KL announcements may use either language.

disruption_pattern <- paste(
  c(
    "gangguan",
    "kelewatan",
    "tergendala",
    "kerosakan",
    "masalah teknikal",
    "kecurian kabel",
    "gangguan bekalan",
    "tren alternatif",
    "tren perantara",
    "perkhidmatan terganggu",
    "disruption",
    "delay",
    "technical issue",
    "technical fault",
    "power outage",
    "power failure",
    "signal failure",
    "signalling",
    "signaling",
    "cable theft",
    "shuttle train",
    "alternative train",
    "service interruption",
    "service suspended",
    "station closure"
  ),
  collapse = "|"
)

# Routine frequency announcements are identified separately
# because a frequency update does not necessarily indicate
# an actual service disruption.

routine_pattern <- paste(
  c(
    "kemaskini kekerapan tren",
    "kemas kini kekerapan tren",
    "rail frequency update",
    "train frequency update"
  ),
  collapse = "|"
)


# 7. Perform preliminary relevance classification -----------

# Detect whether each announcement contains keywords
# associated with rail services, disruptions or routine
# frequency announcements.

disruption_clean <- disruption_clean %>%
  mutate(
    
    has_rail_keyword = str_detect(
      text_normalised,
      rail_pattern
    ),
    
    has_disruption_keyword = str_detect(
      text_normalised,
      disruption_pattern
    ),
    
    has_routine_keyword = str_detect(
      text_normalised,
      routine_pattern
    ),
    
    # Assign a preliminary relevance category.
    #
    # The original classification order is preserved.
    # These categories support manual review and are
    # not final disruption classifications.
    
    relevance_candidate = case_when(
      
      has_rail_keyword & has_disruption_keyword ~
        "Potential rail disruption",
      
      has_routine_keyword ~
        "Routine frequency update",
      
      has_rail_keyword ~
        "Rail-related - needs review",
      
      has_disruption_keyword ~
        "Disruption - mode uncertain",
      
      TRUE ~
        "Low relevance - needs review"
      
    )
    
  )

# Summarise preliminary relevance categories.

relevance_summary <- disruption_clean %>%
  count(relevance_candidate, sort = TRUE) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 2)
  )

print(relevance_summary)


# 8. Define Malay and English date patterns ------------------

# Define month names used in Malay and English announcements.

month_pattern <- paste(
  c(
    "januari", "january",
    "februari", "february",
    "mac", "march",
    "april",
    "mei", "may",
    "jun", "june",
    "julai", "july",
    "ogos", "august",
    "september",
    "oktober", "october",
    "november",
    "disember", "december"
  ),
  collapse = "|"
)

# Construct a regular expression that detects dates
# consisting of a day, month name and four-digit year.
#
# Examples:
# 15 januari 2024
# 8 august 2025

date_pattern <- paste0(
  "\\b[0-9]{1,2}\\s+(",
  month_pattern,
  ")\\s+20[0-9]{2}\\b"
)


# 9. Extract preliminary date evidence ----------------------

disruption_clean <- disruption_clean %>%
  mutate(
    
    # Identify whether the original collection contains
    # a non-empty date value.
    
    has_collected_date =
      !is.na(date) & str_trim(date) != "",
    
    # Extract all date expressions appearing in the text.
    # Multiple dates may occur in a single announcement.
    
    text_date_matches = str_extract_all(
      text_normalised,
      date_pattern
    ),
    
    # Remove repeated occurrences of the same date
    # within each announcement.
    
    text_date_matches = map(
      text_date_matches,
      unique
    ),
    
    # Count the distinct extracted date expressions.
    
    number_of_text_dates = lengths(
      text_date_matches
    ),
    
    # Retain a single date candidate only when exactly
    # one distinct date expression has been extracted.
    #
    # Multiple date expressions remain unresolved.
    
    text_date_candidate = map_chr(
      text_date_matches,
      function(x) {
        
        if (length(x) == 1) {
          x[1]
        } else {
          NA_character_
        }
        
      }
    ),
    
    # Indicate whether any date evidence was found.
    
    has_text_date = number_of_text_dates > 0
    
  )


# 10. Summarise preliminary date evidence --------------------

# Examine the availability of collected dates and dates
# extracted from announcement text.
#
# Extracted dates may represent event dates, publication
# dates or other referenced dates. They are not treated
# as verified publication dates.

text_date_summary <- disruption_clean %>%
  summarise(
    
    total_records = n(),
    
    existing_dates = sum(
      has_collected_date
    ),
    
    missing_existing_dates = sum(
      !has_collected_date
    ),
    
    records_with_text_dates = sum(
      has_text_date
    ),
    
    new_date_candidates = sum(
      !has_collected_date &
        number_of_text_dates == 1
    ),
    
    multiple_text_dates = sum(
      number_of_text_dates > 1
    ),
    
    no_date_evidence = sum(
      !has_collected_date &
        !has_text_date
    )
    
  )

print(text_date_summary, width = Inf)


# 11. Create preliminary duplicate groups -------------------

# Group records containing identical normalised text
# within the same search year.
#
# cur_group_id() assigns a group identifier.
# n() records the number of records within that group.
#
# These groups support manual verification. No records
# are removed or confirmed as duplicate posts yet.

disruption_clean <- disruption_clean %>%
  group_by(
    search_year,
    text_normalised
  ) %>%
  mutate(
    
    duplicate_group_id = cur_group_id(),
    
    duplicate_group_size = n()
    
  ) %>%
  ungroup()


# 12. Assign manual verification priorities -----------------

# Prioritise records according to their preliminary
# relevance and the availability of supporting evidence.
#
# P1: Direct URL verification
# P2: Existing date verification
# P3: Text date verification
# P4: Manual Facebook search
# P5: Relevance review

disruption_clean <- disruption_clean %>%
  mutate(
    
    # Check whether a source URL was collected.
    
    has_url =
      !is.na(url) & str_trim(url) != "",
    
    # Assign verification priority using the original
    # ordered classification rules.
    
    verification_priority = case_when(
      
      relevance_candidate == "Potential rail disruption" &
        has_url ~ 1L,
      
      relevance_candidate == "Potential rail disruption" &
        has_collected_date ~ 2L,
      
      relevance_candidate == "Potential rail disruption" &
        has_text_date ~ 3L,
      
      relevance_candidate == "Potential rail disruption" ~
        4L,
      
      TRUE ~ 5L
      
    ),
    
    # Assign a descriptive reason for each priority.
    
    verification_reason = case_when(
      
      verification_priority == 1 ~
        "Direct URL verification",
      
      verification_priority == 2 ~
        "Existing date verification",
      
      verification_priority == 3 ~
        "Text date verification",
      
      verification_priority == 4 ~
        "Manual Facebook search",
      
      verification_priority == 5 ~
        "Relevance review"
      
    )
    
  )


# 13. Summarise the verification workload --------------------

# Calculate the number of records requiring manual
# verification by year and preliminary relevance category.

verification_workload <- disruption_clean %>%
  group_by(
    search_year,
    relevance_candidate
  ) %>%
  summarise(
    
    total_records = n(),
    
    unique_texts = n_distinct(
      text_normalised
    ),
    
    repeated_texts =
      total_records - unique_texts,
    
    available_dates = sum(
      has_collected_date
    ),
    
    available_urls = sum(
      has_url
    ),
    
    .groups = "drop"
    
  )

print(
  verification_workload,
  n = Inf,
  width = Inf
)

# Summarise the records assigned to each verification priority.

verification_priority_summary <- disruption_clean %>%
  group_by(
    verification_priority,
    verification_reason
  ) %>%
  summarise(
    
    total_records = n(),
    
    unique_groups = n_distinct(
      duplicate_group_id
    ),
    
    truncated_records = sum(
      is_truncated
    ),
    
    .groups = "drop"
    
  ) %>%
  arrange(verification_priority)

print(
  verification_priority_summary,
  width = Inf
)


# 14. Validate data integrity --------------------------------

# Ensure that preprocessing has not removed, reordered
# or modified the original collected records.
#
# This is essential because the completed manual
# verification workbook uses the original record IDs.

stopifnot(
  
  nrow(disruption_clean) ==
    nrow(disruption_raw),
  
  identical(
    disruption_clean$record_id,
    disruption_raw$record_id
  ),
  
  identical(
    disruption_clean$text,
    disruption_raw$text
  ),
  
  identical(
    disruption_clean$source_file,
    disruption_raw$source_file
  ),
  
  anyDuplicated(
    disruption_clean$record_id
  ) == 0,
  
  !anyNA(
    disruption_clean$verification_priority
  ),
  
  all(
    disruption_clean$verification_priority %in% 1:5
  )
  
)


# 15. Export the pre-verification dataset --------------------

# Save the prepared dataset for subsequent generation
# of the manual verification workbook.

preverification_output <- file.path(
  "01_data",
  "intermediate",
  "disruption_preverification.rds"
)

saveRDS(
  disruption_clean,
  preverification_output
)

stopifnot(
  file.exists(preverification_output)
)


# 16. Save the preprocessing audit --------------------------

# Preserve important preprocessing summaries separately
# from the actual analytical dataset.

saveRDS(
  
  list(
    
    text_cleaning_summary =
      text_cleaning_summary,
    
    date_recovery_candidates =
      date_recovery_candidates,
    
    date_recovery_summary =
      date_recovery_summary,
    
    relevance_summary =
      relevance_summary,
    
    text_date_summary =
      text_date_summary,
    
    verification_workload =
      verification_workload,
    
    verification_priority_summary =
      verification_priority_summary
    
  ),
  
  file.path(
    "03_outputs",
    "audit",
    "disruption_preverification_audit.rds"
  )
  
)

message("Disruption pre-verification completed.")
message("Total records retained: ", nrow(disruption_clean))
message("Output saved to: ", preverification_output)
