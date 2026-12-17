
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 10_disruption_date_normalisation.R
# Purpose: Normalise and evaluate disruption date evidence
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================


# 1. Load required packages ----------------------------------

# dplyr performs data transformation and aggregation.
# stringr handles text and regular expressions.
# purrr applies date-parsing functions to individual records.
# tidyr reshapes data between wide and long formats.

library(dplyr)
library(stringr)
library(purrr)
library(tidyr)


# 2. Import consolidated verification data -------------------

disruption_master <- readRDS(
  file.path(
    "01_data",
    "intermediate",
    "disruption_master_consolidated.rds"
  )
)

# Confirm record completeness and identifier uniqueness.

stopifnot(
  nrow(disruption_master) == 1566L,
  !anyNA(disruption_master$record_id),
  anyDuplicated(disruption_master$record_id) == 0
)


# 3. Define a helper function --------------------------------

# Identify non-missing and non-empty character values.

has_value <- function(x) {
  !is.na(x) & str_trim(x) != ""
}


# 4. Identify date evidence fields ---------------------------

# Keep the four sources of date evidence separate because
# they represent different levels and types of information.

date_columns <- c(
  "verified_post_date",
  "verified_event_date",
  "collected_date",
  "extracted_dates"
)

# Verify that all required date fields exist.

stopifnot(
  all(date_columns %in% names(disruption_master))
)


# 5. Examine date availability ------------------------------

# Calculate date coverage for each source of evidence.

date_availability_master <- map_dfr(
  date_columns,
  function(col) {
    
    x <- disruption_master[[col]]
    
    tibble(
      field = col,
      total_records = length(x),
      available = sum(has_value(x)),
      missing = sum(!has_value(x)),
      coverage_percentage = round(
        mean(has_value(x)) * 100,
        2
      )
    )
    
  }
)

print(date_availability_master, width = Inf)


# 6. Create a date format inventory --------------------------

# Convert the four date columns into long format.
#
# Each record produces four rows representing its
# available date evidence fields.

date_inventory <- disruption_master %>%
  select(
    record_id,
    source_sheet,
    relevance_status,
    verification_status,
    all_of(date_columns)
  ) %>%
  pivot_longer(
    cols = all_of(date_columns),
    names_to = "date_field",
    values_to = "date_value"
  ) %>%
  mutate(
    
    date_value = str_squish(date_value),
    
    # Identify date formats before attempting conversion.
    
    date_format = case_when(
      
      !has_value(date_value) ~
        "Missing",
      
      str_detect(
        date_value,
        "^[0-9]{5}(\\.[0-9]+)?$"
      ) ~
        "Possible Excel serial date",
      
      str_detect(
        date_value,
        "^\\d{4}-\\d{2}-\\d{2}$"
      ) ~
        "ISO date",
      
      str_detect(
        date_value,
        "^\\d{1,2}[- /][A-Za-z]+[- /]\\d{2,4}$"
      ) ~
        "Day-month-year text",
      
      str_detect(
        date_value,
        "^\\d{1,2}[-/]\\d{1,2}[-/]\\d{2,4}$"
      ) ~
        "Numeric date",
      
      TRUE ~
        "Other or complex date"
      
    )
    
  )

# Confirm that all four date fields are represented.

stopifnot(
  nrow(date_inventory) ==
    nrow(disruption_master) * length(date_columns)
)

# Summarise the observed date formats with examples.

date_format_summary <- date_inventory %>%
  group_by(date_field, date_format) %>%
  summarise(
    
    records = n(),
    
    examples = paste(
      head(unique(na.omit(date_value)), 3),
      collapse = " | "
    ),
    
    .groups = "drop"
    
  )

print(date_format_summary, n = Inf, width = Inf)


# 7. Define Malay and English month names --------------------

# Map full and abbreviated month names to their
# corresponding numerical month values.
#
# This avoids dependence on the operating system's
# language and date locale.

month_lookup <- c(
  
  jan = 1L, january = 1L, januari = 1L,
  
  feb = 2L, february = 2L, februari = 2L,
  
  mar = 3L, march = 3L, mac = 3L,
  
  apr = 4L, april = 4L,
  
  may = 5L, mei = 5L,
  
  jun = 6L, june = 6L,
  
  jul = 7L, july = 7L, julai = 7L,
  
  aug = 8L, august = 8L, ogos = 8L,
  
  sep = 9L, sept = 9L, september = 9L,
  
  oct = 10L, october = 10L,
  okt = 10L, oktober = 10L,
  
  nov = 11L, november = 11L,
  
  dec = 12L, december = 12L,
  dis = 12L, disember = 12L
  
)


# 8. Define a single-date parsing function -------------------

# Convert supported date formats into YYYY-MM-DD.
#
# Unsupported or invalid dates return NA rather than
# being assigned an assumed calendar date.

parse_one_date <- function(x) {
  
  # Return a missing value for empty input.
  
  if (!has_value(x)) {
    return(NA_character_)
  }
  
  # Standardise capitalisation and whitespace.
  
  x <- str_to_lower(str_squish(x))
  
  
  # Format 1: Excel serial date ----------------------------
  
  # Excel stores dates as numerical day counts.
  # The origin 1899-12-30 accounts for the standard
  # Excel 1900 date system.
  #
  # floor() removes fractional time-of-day components.
  
  if (str_detect(x, "^[0-9]{5}(\\.[0-9]+)?$")) {
    
    result <- as.Date(
      floor(as.numeric(x)),
      origin = "1899-12-30"
    )
    
    return(as.character(result))
    
  }
  
  
  # Format 2: ISO date -------------------------------------
  
  # Validate dates already expressed as YYYY-MM-DD.
  
  if (str_detect(x, "^\\d{4}-\\d{2}-\\d{2}$")) {
    
    result <- as.Date(
      x,
      format = "%Y-%m-%d"
    )
    
    # Reject invalid calendar dates.
    
    if (
      is.na(result) ||
      format(result, "%Y-%m-%d") != x
    ) {
      return(NA_character_)
    }
    
    return(as.character(result))
    
  }
  
  
  # Format 3: Day-month-year -------------------------------
  
  # Examples:
  # 19 Mei 2023
  # 26-Oct-25
  # 3 Februari 2023
  
  dmy_match <- str_match(
    x,
    "^(\\d{1,2})[- /]+([a-z]+)[- /]+(\\d{2}|\\d{4})$"
  )
  
  
  # Format 4: Month-day-year -------------------------------
  
  # Example:
  # April 2, 2026
  
  mdy_match <- str_match(
    x,
    "^([a-z]+)\\s+(\\d{1,2}),?\\s+(\\d{4})$"
  )
  
  
  # Extract day, month and year components.
  
  if (!is.na(dmy_match[1, 1])) {
    
    day <- as.integer(dmy_match[1, 2])
    
    month <- unname(
      month_lookup[dmy_match[1, 3]]
    )
    
    year <- as.integer(dmy_match[1, 4])
    
  } else if (!is.na(mdy_match[1, 1])) {
    
    month <- unname(
      month_lookup[mdy_match[1, 2]]
    )
    
    day <- as.integer(mdy_match[1, 3])
    
    year <- as.integer(mdy_match[1, 4])
    
  } else {
    
    # Unsupported date formats remain unresolved.
    
    return(NA_character_)
    
  }
  
  
  # Interpret two-digit years within the 2000s.
  
  if (year < 100) {
    year <- year + 2000L
  }
  
  # Check whether the extracted components are valid.
  
  if (anyNA(c(day, month, year))) {
    return(NA_character_)
  }
  
  if (day < 1L || day > 31L) {
    return(NA_character_)
  }
  
  # Construct a standardised date string.
  
  iso_date <- sprintf(
    "%04d-%02d-%02d",
    year,
    month,
    day
  )
  
  # Convert the date string into an R Date object.
  
  result <- as.Date(
    iso_date,
    format = "%Y-%m-%d"
  )
  
  # Reject invalid calendar dates, including dates such
  # as 31 February.
  
  if (
    is.na(result) ||
    format(result, "%Y-%m-%d") != iso_date
  ) {
    return(NA_character_)
  }
  
  return(as.character(result))
  
}


# 9. Test the single-date parser -----------------------------

# Test representative date formats before applying
# the function to the complete dataset.

date_test <- c(
  "45065",
  "45226",
  "44931",
  "19 Mei 2023",
  "3 Februari 2023",
  "27 Oktober 2023",
  "23 mac 2023",
  "April 2, 2026",
  "26-Oct-25",
  "2026-09-25",
  "31-Feb-2025",
  NA_character_
)

date_test_results <- tibble(
  
  original = date_test,
  
  normalized = map_chr(
    date_test,
    parse_one_date
  )
  
)

print(date_test_results, n = Inf)

# Verify selected expected outcomes.

stopifnot(
  
  parse_one_date("45065") == "2023-05-19",
  
  parse_one_date("19 Mei 2023") == "2023-05-19",
  
  parse_one_date("April 2, 2026") == "2026-04-02",
  
  parse_one_date("26-Oct-25") == "2025-10-26",
  
  is.na(parse_one_date("31-Feb-2025")),
  
  is.na(parse_one_date("2025-02-31"))
  
)


# 10. Define a multiple-date parsing function ----------------

# Some announcements contain multiple possible dates.
#
# Preserve all valid dates instead of selecting one
# arbitrarily.

parse_date_cell <- function(x) {
  
  empty_dates <- as.Date(character())
  
  # Identify missing date evidence.
  
  if (!has_value(x)) {
    
    return(
      list(
        dates = empty_dates,
        status = "Missing"
      )
    )
    
  }
  
  x <- str_squish(x)
  
  # Attempt single-date parsing first.
  #
  # This prevents valid dates containing a comma,
  # such as April 2, 2026, from being split unnecessarily.
  
  single_date <- parse_one_date(x)
  
  if (!is.na(single_date)) {
    
    return(
      list(
        dates = as.Date(single_date),
        status = "Single date"
      )
    )
    
  }
  
  # Separate multiple date expressions using
  # semicolons, commas or conjunctions.
  
  date_parts <- str_split(
    x,
    regex(
      "\\s*(?:;|,|\\band\\b|\\bdan\\b)\\s*",
      ignore_case = TRUE
    )
  )[[1]]
  
  date_parts <- str_trim(date_parts)
  
  # Parse each extracted date expression.
  
  parsed_parts <- map_chr(
    date_parts,
    parse_one_date
  )
  
  # Retain unresolved cells for review if any date
  # expression cannot be parsed reliably.
  
  if (
    length(date_parts) < 2L ||
    anyNA(parsed_parts)
  ) {
    
    return(
      list(
        dates = empty_dates,
        status = "Unparsed - review"
      )
    )
    
  }
  
  # Remove repeated dates and sort chronologically.
  
  parsed_dates <- sort(
    unique(as.Date(parsed_parts))
  )
  
  # Distinguish single and multiple date outcomes.
  
  return(
    
    list(
      
      dates = parsed_dates,
      
      status = if (length(parsed_dates) > 1L) {
        "Multiple dates"
      } else {
        "Single date"
      }
      
    )
    
  )
  
}


# 11. Parse all available date evidence ---------------------

# Apply the date parser to every date field.
#
# A list column preserves multiple dates associated
# with the same record and evidence source.

date_parsed <- date_inventory %>%
  mutate(
    
    parsed = map(
      date_value,
      parse_date_cell
    ),
    
    parse_status = map_chr(
      parsed,
      "status"
    ),
    
    parsed_dates = map(
      parsed,
      "dates"
    ),
    
    n_parsed_dates = lengths(
      parsed_dates
    ),
    
    # Create a readable representation for inspection.
    
    parsed_date_display = map_chr(
      parsed_dates,
      ~ paste(
        format(.x, "%Y-%m-%d"),
        collapse = "; "
      )
    ),
    
    # Record 984 contains conflicting year evidence
    # identified during manual verification.
    #
    # Preserve this uncertainty rather than assigning
    # an unsupported publication or event date.
    
    date_evidence_conflict =
      record_id == 984L &
      date_field %in% c(
        "verified_post_date",
        "verified_event_date"
      )
    
  ) %>%
  select(-parsed)


# 12. Evaluate date parsing outcomes ------------------------

# Summarise successful, missing and unresolved date fields.

date_parse_summary <- date_parsed %>%
  count(
    date_field,
    parse_status
  )

print(
  date_parse_summary,
  n = Inf,
  width = Inf
)

# Inspect complex manually verified date expressions.

complex_date_validation <- date_parsed %>%
  filter(
    
    date_field %in% c(
      "verified_post_date",
      "verified_event_date"
    ),
    
    date_format == "Other or complex date"
    
  ) %>%
  select(
    record_id,
    date_field,
    date_value,
    parsed_date_display,
    n_parsed_dates,
    parse_status
  )

print(
  as.data.frame(complex_date_validation),
  row.names = FALSE
)

# Retain all non-empty date fields that could not
# be converted into structured dates.

unparsed_date_fields <- date_parsed %>%
  filter(
    parse_status == "Unparsed - review"
  )


# 13. Check date coverage ------------------------------------

# Expand parsed date lists into individual date records.
# This allows calendar range validation.

parsed_date_long <- date_parsed %>%
  select(
    record_id,
    date_field,
    parse_status,
    parsed_dates
  ) %>%
  unnest_longer(
    parsed_dates,
    values_to = "normalized_date"
  )

# Examine the minimum and maximum dates by evidence type.

date_range_summary <- parsed_date_long %>%
  group_by(date_field) %>%
  summarise(
    minimum_date = min(normalized_date),
    maximum_date = max(normalized_date),
    .groups = "drop"
  )

print(date_range_summary, width = Inf)

# Identify date evidence outside the study years.
#
# Out-of-period evidence is recorded for review
# rather than silently removed.

out_of_period_dates <- parsed_date_long %>%
  filter(
    
    normalized_date < as.Date("2023-01-01") |
      
      normalized_date > as.Date("2026-12-31")
    
  )

print(
  out_of_period_dates,
  n = Inf,
  width = Inf
)


# 14. Construct record-level date profiles -------------------

# Reshape the parsed date evidence into wide format.
#
# Each record retains a separate list of publication,
# event, collected and extracted dates.

date_profile <- date_parsed %>%
  select(
    record_id,
    date_field,
    parsed_dates
  ) %>%
  pivot_wider(
    
    names_from = date_field,
    
    values_from = parsed_dates,
    
    names_prefix = "parsed_"
    
  )

# Ensure that each record has one date profile.

stopifnot(
  
  nrow(date_profile) == nrow(disruption_master),
  
  anyDuplicated(date_profile$record_id) == 0
  
)


# 15. Integrate date profiles -------------------------------

# Attach structured date evidence to the master dataset
# using the unique record identifier.

disruption_dated <- disruption_master %>%
  left_join(
    date_profile,
    by = "record_id"
  ) %>%
  mutate(
    
    # Count the available dates for each evidence source.
    
    n_post_dates = lengths(
      parsed_verified_post_date
    ),
    
    n_event_dates = lengths(
      parsed_verified_event_date
    ),
    
    n_collected_dates = lengths(
      parsed_collected_date
    ),
    
    n_extracted_dates = lengths(
      parsed_extracted_dates
    ),
    
    # Preserve manually identified conflicting evidence.
    
    date_evidence_conflict =
      record_id == 984L
    
  )

# Confirm that the join has not increased or reduced
# the number of collected records.

stopifnot(
  
  nrow(disruption_dated) == 1566L,
  
  anyDuplicated(disruption_dated$record_id) == 0,
  
  identical(
    disruption_dated$record_id,
    disruption_master$record_id
  )
  
)


# 16. Classify date evidence ---------------------------------

# Categorise records according to the availability,
# type and ambiguity of their structured date evidence.

disruption_dated <- disruption_dated %>%
  mutate(
    
    date_evidence_type = case_when(
      
      date_evidence_conflict ~
        "Conflicting date evidence",
      
      n_post_dates > 1L ~
        "Multiple candidate post dates",
      
      n_event_dates > 1L ~
        "Multiple recorded event dates",
      
      n_event_dates == 1L ~
        "Single recorded event date",
      
      n_post_dates == 1L ~
        "Post date only",
      
      n_collected_dates > 0L ~
        "Collected date only or with text dates",
      
      n_extracted_dates > 0L ~
        "Extracted text date only",
      
      TRUE ~
        "No structured date evidence"
      
    )
    
  )

date_evidence_summary <- disruption_dated %>%
  count(
    date_evidence_type,
    sort = TRUE
  )

print(
  date_evidence_summary,
  n = Inf
)


# 17. Identify primary date candidates -----------------------

# Identify relevant and verified announcements containing
# exactly one recorded event date, no ambiguous publication
# dates and no manually identified date conflict.
#
# This flag identifies candidate records for subsequent
# analytical processing. It is not final model eligibility.

disruption_dated <- disruption_dated %>%
  mutate(
    
    primary_date_candidate = coalesce(
      
      relevance_status == "Relevant" &
        
        verification_status == "Verified" &
        
        n_event_dates == 1L &
        
        n_post_dates <= 1L &
        
        !date_evidence_conflict,
      
      FALSE
      
    )
    
  )

primary_date_summary <- disruption_dated %>%
  count(primary_date_candidate)

print(primary_date_summary)


# 18. Examine supplementary date evidence -------------------

# Records classified as Multiple matches may contain
# alternative dates in their manual verification notes.
#
# These dates are supplementary evidence and are not
# treated as confirmed publication or event dates.

multiple_match_records <- disruption_dated %>%
  filter(
    verification_status == "Multiple matches"
  )

# Summarise available supporting information.

multiple_match_summary <- multiple_match_records %>%
  summarise(
    
    total_records = n(),
    
    with_notes = sum(
      has_value(verification_notes)
    ),
    
    with_verified_url = sum(
      has_value(verified_url)
    ),
    
    with_verified_text = sum(
      has_value(verified_full_text)
    ),
    
    with_duplicate_reference = sum(
      has_value(duplicate_of_record_id)
    )
    
  )

print(multiple_match_summary, width = Inf)


# 19. Extract candidate timestamps from notes ---------------

# Construct a month pattern using the bilingual
# month dictionary.

month_pattern <- paste(
  names(month_lookup),
  collapse = "|"
)

# Identify date expressions with optional timestamps.
#
# Example:
# 19 Mei 2023 8:30 PAGI

note_timestamp_pattern <- regex(
  
  paste0(
    
    "\\b\\d{1,2}\\s+(?:",
    
    month_pattern,
    
    ")\\s+\\d{4}\\b",
    
    "(?:\\s+\\d{1,2}:\\d{2}\\s*",
    
    "(?:PAGI|PTG|MALAM|AM|PM))?"
    
  ),
  
  ignore_case = TRUE
  
)

# Extract candidate timestamps from verification notes.

note_date_evidence <- multiple_match_records %>%
  select(
    record_id,
    search_year,
    verification_status,
    verification_notes
  ) %>%
  mutate(
    
    candidate_timestamps = str_extract_all(
      str_squish(verification_notes),
      note_timestamp_pattern
    ),
    
    n_candidate_timestamps = lengths(
      candidate_timestamps
    )
    
  )


# 20. Normalise supplementary candidate dates ---------------

# Define a pattern that extracts the calendar date
# without the associated time component.

note_date_pattern <- regex(
  
  paste0(
    "\\b\\d{1,2}\\s+(?:",
    month_pattern,
    ")\\s+\\d{4}\\b"
  ),
  
  ignore_case = TRUE
  
)

# Expand candidate timestamp lists into individual rows.

note_candidate_dates <- note_date_evidence %>%
  select(
    record_id,
    search_year,
    candidate_timestamps
  ) %>%
  unnest_longer(
    
    candidate_timestamps,
    
    values_to = "candidate_timestamp"
    
  ) %>%
  mutate(
    
    # Extract the calendar date component.
    
    candidate_date_raw = str_extract(
      candidate_timestamp,
      note_date_pattern
    ),
    
    # Convert the extracted date to an R Date object.
    
    candidate_date = as.Date(
      map_chr(
        candidate_date_raw,
        parse_one_date
      )
    ),
    
    # Standardise timestamp text for duplicate comparison.
    
    candidate_timestamp = str_to_lower(
      str_squish(candidate_timestamp)
    ),
    
    # Identify candidate dates within the study years.
    
    within_study_period = coalesce(
      
      candidate_date >= as.Date("2023-01-01") &
        
        candidate_date <= as.Date("2026-12-31"),
      
      FALSE
      
    ),
    
    # Retain evidence provenance and uncertainty.
    
    evidence_source =
      "Manual verification notes",
    
    evidence_status =
      "Unresolved candidate match"
    
  ) %>%
  
  # Remove repeated timestamp expressions within
  # the same record.
  
  distinct(
    record_id,
    candidate_timestamp,
    .keep_all = TRUE
  )


# 21. Summarise supplementary date evidence -----------------

note_candidate_audit <- note_candidate_dates %>%
  summarise(
    
    total_candidate_timestamps = n(),
    
    unique_source_records = n_distinct(
      record_id
    ),
    
    unique_calendar_dates = n_distinct(
      candidate_date,
      na.rm = TRUE
    ),
    
    parsing_failures = sum(
      is.na(candidate_date)
    ),
    
    within_period = sum(
      within_study_period
    ),
    
    outside_period = sum(
      
      !is.na(candidate_date) &
        
        !within_study_period
      
    )
    
  )

print(
  note_candidate_audit,
  width = Inf
)


# 22. Export supplementary date evidence ---------------------

# Store unresolved candidate dates separately so that
# they are not confused with confirmed disruption dates.

saveRDS(
  
  list(
    
    record_evidence =
      note_date_evidence,
    
    candidate_dates =
      note_candidate_dates,
    
    audit =
      note_candidate_audit
    
  ),
  
  file.path(
    "01_data",
    "intermediate",
    "disruption_note_date_evidence.rds"
  )
  
)


# 23. Save the date normalisation audit ----------------------

# Preserve the date inventory, parsing outcomes,
# unresolved values and calendar range checks.

saveRDS(
  
  list(
    
    date_availability =
      date_availability_master,
    
    date_inventory =
      date_inventory,
    
    date_format_summary =
      date_format_summary,
    
    date_test_results =
      date_test_results,
    
    date_parsed =
      date_parsed,
    
    parse_summary =
      date_parse_summary,
    
    complex_dates =
      complex_date_validation,
    
    unparsed_date_fields =
      unparsed_date_fields,
    
    date_range_summary =
      date_range_summary,
    
    out_of_period_dates =
      out_of_period_dates,
    
    date_evidence_summary =
      date_evidence_summary,
    
    primary_date_summary =
      primary_date_summary,
    
    multiple_match_summary =
      multiple_match_summary,
    
    note_candidate_audit =
      note_candidate_audit
    
  ),
  
  file.path(
    "03_outputs",
    "audit",
    "disruption_date_audit.rds"
  )
  
)


# 24. Export the normalised disruption dataset ---------------

date_output <- file.path(
  "01_data",
  "intermediate",
  "disruption_date_normalized.rds"
)

# Save all original records and their structured
# date evidence for subsequent processing.

saveRDS(
  disruption_dated,
  date_output
)

stopifnot(
  file.exists(date_output),
  nrow(disruption_dated) == 1566L,
  anyDuplicated(disruption_dated$record_id) == 0
)

message("Disruption date normalisation completed.")

message(
  "Total records retained: ",
  nrow(disruption_dated)
)

message(
  "Output saved to: ",
  date_output
)
